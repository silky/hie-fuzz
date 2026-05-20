{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
module HieFuzz.Driver
  ( DriverError(..)
  , SessionConfig(..)
  , defaultSessionConfig
  , CompiledModule(..)
  , compileToHie
  , compileToHieDefault
  , compileToHieRich
  , loadHieFile
  ) where

import Control.Exception (try, SomeException)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Control.Monad (filterM)
import Data.Char (isDigit)
import Data.List (isPrefixOf)
import System.Directory
  (doesFileExist, doesDirectoryExist, listDirectory, withCurrentDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeBaseName)
import System.IO.Temp (withSystemTempDirectory)
import System.Process
  (readCreateProcessWithExitCode, proc, readProcess, CreateProcess(..))

import qualified GHC
import qualified GHC.Driver.Session as DynFlags
import GHC.Driver.Env.Types (HscEnv)
import GHC.Driver.Monad (liftIO)
import GHC.Iface.Ext.Binary (readHieFile, hie_file_result)
import GHC.Iface.Ext.Types (HieFile)
import GHC.Tc.Types (TcGblEnv)
import GHC.Types.Name.Cache (initNameCache)
import GHC.Types.SrcLoc (mkGeneralLocated)

import HieFuzz.StderrCapture (withCapturedStderr)

data DriverError
  = GhcCompileFailed { ghcExitCode :: !Int, ghcStderr :: !String }
  | HieFileMissing  { expectedPath :: !FilePath }
  | CabalSetupFailed !String
  | GhcApiFailed !String   -- thrown by the GHC-library path
  | HieVersionMismatch
      { hvmExpected :: !String       -- ^ version hie-fuzz was built with
      , hvmFound    :: !String       -- ^ version that wrote the HIE
      , hvmHint     :: !String       -- ^ user-actionable suggestion
      }
  deriving (Show, Eq)

-- | Rich result of a GHC-library compile. Carries the same artefacts the
-- shell-out path returns, plus the live `HscEnv` and `TcGblEnv` so
-- callers can do iface lookups and read use-site instantiated types.
--
-- Note: `cmHscEnv` and `cmTcGblEnv` are valid only inside the same
-- process; they're not serialisable across boundaries.
data CompiledModule = CompiledModule
  { cmHieFile  :: !HieFile
  , cmSource   :: !ByteString
  , cmHscEnv   :: !HscEnv
  , cmTcGblEnv :: !TcGblEnv
  }

-- | Knobs for the GHC invocation. The default (`defaultSessionConfig`)
-- reproduces the v1 behavior: plain `ghc -fwrite-ide-info`, no extra
-- flags, no cabal environment. Cabal projects layer on extra `-i` paths,
-- `-package` flags, and language pragmas via `scExtraGhcArgs`.
data SessionConfig = SessionConfig
  { scIncludeDirs   :: ![FilePath]  -- ^ Passed as `-i<dir>` to GHC.
  , scExtraGhcArgs  :: ![String]    -- ^ Verbatim extra args (last; can override).
  , scPackageEnv    :: !(Maybe FilePath)
    -- ^ Path to a `.ghc.environment.*` file; `Just` translates to
    -- `-package-env <path>`. Used by cabal mode to pick up the project's
    -- build-deps without re-resolving them. `Nothing` means use whatever
    -- the global package env is (default).
  , scCwd           :: !(Maybe FilePath)
    -- ^ Working directory to run `ghc` in. Cabal's environment files
    -- carry RELATIVE `package-db dist-newstyle/...` lines that GHC
    -- resolves against the current dir; `--cabal DIR` therefore needs
    -- DIR as the CWD or those lookups miss. `Nothing` inherits the
    -- parent's CWD (the default).
  } deriving (Show, Eq)

defaultSessionConfig :: SessionConfig
defaultSessionConfig = SessionConfig
  { scIncludeDirs   = []
  , scExtraGhcArgs  = []
  , scPackageEnv    = Nothing
  , scCwd           = Nothing
  }

-- | Compile a single Haskell file under a `SessionConfig`. Produces the HIE
-- artifact in a temp dir and returns the typechecked HieFile together with
-- the original source bytes. See `defaultSessionConfig` for the no-knobs
-- case (equivalent to the v1 behavior).
compileToHie :: SessionConfig -> FilePath -> IO (Either DriverError (HieFile, ByteString))
compileToHie cfg src = do
  srcBytes <- BS.readFile src
  -- Cabal's dev shells often put a project-pinned `ghc` on PATH whose
  -- version differs from the one hie-fuzz was linked against. The HIE
  -- format is per-GHC-major-version; cross-version reads panic deep
  -- inside `readHieFile`. Probe early and surface a clean error.
  vcheck <- checkGhcVersion (scCwd cfg)
  case vcheck of
    Left e -> pure (Left e)
    Right () -> withSystemTempDirectory "hie-fuzz-" $ \tmp -> do
      let baseArgs =
            [ "-fwrite-ide-info"
            , "-hiedir", tmp
            , "-fno-code"
            , "-fno-write-interface"
            ]
          includeArgs = concatMap (\d -> ["-i" ++ d]) (scIncludeDirs cfg)
          envArgs     = case scPackageEnv cfg of
            Nothing -> []
            Just p  -> ["-package-env", p]
          -- `-Wno-unused-packages` (and `-w` in the rich path) live at the
          -- *end* of the arg list so they win the last-flag-wins race
          -- against `-Wall` / `-Wunused-packages` that real projects'
          -- `ghc-options` inject via `scExtraGhcArgs`. Putting them in
          -- baseArgs (i.e. first) lets the project's own flags re-enable
          -- the warning we're trying to suppress.
          baseSuppress = ["-Wno-unused-packages"]
          runGhc extraSuppress = do
            let args = baseArgs ++ includeArgs ++ envArgs
                    ++ scExtraGhcArgs cfg ++ baseSuppress ++ extraSuppress
                    ++ [src]
                procSpec = (proc "ghc" args) { cwd = scCwd cfg }
            readCreateProcessWithExitCode procSpec ""
      (ec0, _out0, err0) <- runGhc []
      -- On a typechecker-rejection, retry once with
      -- `-fdefer-type-errors` so we still get an HIE artefact to walk.
      -- Files with marginal type errors then yield mutations for the
      -- *valid* functions in the same file. Driver-level failures
      -- (parse error, missing module, etc.) don't benefit from the
      -- retry, so we leave them as the original error.
      (ec, err) <- case ec0 of
        ExitFailure _ | looksLikeTypeError err0 -> do
          (ec1, _, err1) <- runGhc ["-fdefer-type-errors", "-fdefer-typed-holes"]
          pure (ec1, err1)
        _ -> pure (ec0, err0)
      case ec of
        ExitFailure c ->
          pure (Left (GhcCompileFailed c err))
        ExitSuccess -> do
          -- GHC writes the HIE file at `<hiedir>/<mod-path>.hie`, where
          -- mod-path mirrors the module's dotted namespace
          -- (`Test.Tasty.HieCache` -> `Test/Tasty/HieCache.hie`). For a
          -- bare top-level module the path is just `<basename>.hie`.
          -- We don't have the module name handy, so we search the temp
          -- dir for the unique `.hie` file produced by this compile.
          let base       = takeBaseName src
              primaryHie = tmp </> base ++ ".hie"
          primaryOk <- doesFileExist primaryHie
          mHie <- if primaryOk
                    then pure (Just primaryHie)
                    else findHieFile tmp base
          case mHie of
            Nothing -> pure (Left (HieFileMissing primaryHie))
            Just p  -> do
              loadAttempt <- try (loadHieFile p)
              case loadAttempt :: Either SomeException HieFile of
                Right hf -> pure (Right (hf, srcBytes))
                Left e   -> pure (Left (interpretLoadFailure (show e)))

-- | Heuristic: does this stderr look like a typechecker rejection (as
-- opposed to a parse error, missing module, or wrong package
-- environment)? The retry with `-fdefer-type-errors` only makes sense
-- for the former; for the latter, deferring won't help and we want
-- the original error to surface.
looksLikeTypeError :: String -> Bool
looksLikeTypeError err =
  any (`isInfixOf'` err)
    [ "Couldn't match"
    , "No instance for"
    , "Ambiguous type variable"
    , "Could not deduce"
    , "Variable not in scope"
    , "Not in scope:"
    , "Rigid type variable"
    , "type doesn't match"
    , "type signature"
    , "is applied to too many arguments"
    , "is applied to too few arguments"
    , "Occurs check"
    , "expected type"
    , "Expected:"
    , "Cannot satisfy"
    ]
  where
    isInfixOf' needle hay = any (needle `isPrefixOf`) (tails' hay)
    tails' xs = xs : case xs of { [] -> []; _:rest -> tails' rest }

-- | If the panic was the well-known "hie file versions don't match",
-- surface that as a structured `HieVersionMismatch`. Otherwise wrap
-- the original message as a `GhcApiFailed`.
interpretLoadFailure :: String -> DriverError
interpretLoadFailure msg
  | "hie file versions don't match" `isInfixOfStr` msg
  = let (expected, found) = parseVersions msg
        builtFor = ghcBuiltVersion
    in HieVersionMismatch
         { hvmExpected = expected `orDefault` builtFor
         , hvmFound    = found
         , hvmHint     =
             "The `ghc` on PATH wrote HIE format " <> found
             <> " but hie-fuzz was linked against GHC " <> (expected `orDefault` builtFor)
             <> ". Run hie-fuzz from a shell where `ghc --version` reports "
             <> (expected `orDefault` builtFor) <> "."
         }
  | otherwise = GhcApiFailed msg
  where
    isInfixOfStr needle hay = any (needle `isPrefixOf`) (tails' hay)
    tails' xs = xs : case xs of { [] -> []; _:rest -> tails' rest }
    -- Pull "Expected 9103 but got 9067" out of the panic text.
    parseVersions s =
      let afterExp = dropWhilePrefix "Expected " (afterFirst "Expected " s)
          (expN, restE) = span isDigit afterExp
          afterGot = dropWhilePrefix " but got " restE
          (gotN, _) = span isDigit afterGot
      in (expN, gotN)
    afterFirst pat s = case search pat s of
      Just i  -> drop (i + length pat) s
      Nothing -> ""
    dropWhilePrefix p s = case stripPrefix' p s of
      Just rest -> rest
      Nothing   -> s
    stripPrefix' [] xs = Just xs
    stripPrefix' _ [] = Nothing
    stripPrefix' (p:ps) (x:xs) | p == x = stripPrefix' ps xs
    stripPrefix' _ _ = Nothing
    search _ [] = Nothing
    search pat s@(_:rest)
      | take (length pat) s == pat = Just 0
      | otherwise = (1 +) <$> search pat rest
    orDefault a b = if null a then b else a

-- | Probe the `ghc` binary on PATH (or in `cwd`'s shell) and confirm its
-- major.minor matches the GHC library hie-fuzz was linked with. A
-- mismatch is reported as `HieVersionMismatch` *before* we waste a
-- compile cycle producing an unreadable HIE.
checkGhcVersion :: Maybe FilePath -> IO (Either DriverError ())
checkGhcVersion mCwd = do
  let probe = (proc "ghc" ["--numeric-version"]) { cwd = mCwd }
  attempt <- try (readCreateProcessWithExitCode probe "")
  case attempt :: Either SomeException (ExitCode, String, String) of
    Right (ExitSuccess, out, _) ->
      let pathV  = trim out
          builtV = ghcBuiltVersion
      in if majorMinor pathV == majorMinor builtV
           then pure (Right ())
           else pure (Left HieVersionMismatch
                 { hvmExpected = builtV
                 , hvmFound    = pathV
                 , hvmHint     =
                     "The `ghc` on PATH is " <> pathV
                     <> " but hie-fuzz was linked against GHC " <> builtV
                     <> ". Run hie-fuzz from a shell where `ghc --version` reports "
                     <> builtV <> ", or rebuild hie-fuzz against GHC " <> pathV <> "."
                 })
    -- If we can't probe ghc, let the main compile path produce its
    -- own structured error (don't fail prematurely here).
    _ -> pure (Right ())
  where
    trim = reverse . dropWhile (`elem` ['\n', '\r', ' ', '\t'])
         . reverse . dropWhile (`elem` ['\n', '\r', ' ', '\t'])
    majorMinor v = takeWhile (/= '.') v
                ++ ("." ++ takeWhile (/= '.')
                              (drop 1 (dropWhile (/= '.') v)))

-- | The GHC version hie-fuzz was *linked* against. Sourced from CPP
-- macros that `cabal` / `ghc` always provide.
ghcBuiltVersion :: String
ghcBuiltVersion = VERSION_ghc

-- | The pre-SessionConfig API. Equivalent to `compileToHie defaultSessionConfig`.
compileToHieDefault :: FilePath -> IO (Either DriverError (HieFile, ByteString))
compileToHieDefault = compileToHie defaultSessionConfig

-- | Recursively walk `root` for a `<base>.hie` file. Used when GHC writes
-- the HIE under a module-path subdirectory (e.g. `Test/Tasty/HieCache.hie`).
findHieFile :: FilePath -> String -> IO (Maybe FilePath)
findHieFile root base = go root
  where
    target = base ++ ".hie"
    go dir = do
      entries <- listDirectory dir
      let here = filter (== target) entries
      case here of
        (h:_) -> pure (Just (dir </> h))
        []    -> do
          subdirs <- filterM (doesDirectoryExist . (dir </>)) entries
          tryDirs (map (dir </>) subdirs)
    tryDirs []     = pure Nothing
    tryDirs (d:ds) = do
      r <- go d
      case r of
        Just p  -> pure (Just p)
        Nothing -> tryDirs ds

loadHieFile :: FilePath -> IO HieFile
loadHieFile path = do
  nc <- initNameCache 'z' []
  hie_file_result <$> readHieFile nc path

-- | The GHC-library-based path. Invokes GHC programmatically, captures
-- the typechecked module, and ALSO writes the HIE artefact (driven by
-- `-fwrite-ide-info` in DynFlags). Returns the full CompiledModule.
--
-- libdir is sourced from `ghc --print-libdir`, since `ghc-paths` isn't a
-- build-dep. The cost is one extra subprocess at session startup; we
-- could memoise but the call is microseconds.
compileToHieRich
  :: SessionConfig
  -> FilePath
  -> IO (Either DriverError CompiledModule)
compileToHieRich cfg srcPath = withMaybeCwd (scCwd cfg) $ do
  srcBytes <- BS.readFile srcPath
  libdir   <- trimEnd <$> readProcess "ghc" ["--print-libdir"] ""
  -- Redirect fd 2 for the duration of the GHC-API run so that
  -- bare OS-level error messages (e.g., the dyn linker's
  -- "undefined symbol ... GLIBC_PRIVATE" when a Nix glibc is
  -- inconsistent) don't leak into hie-fuzz's stderr unattributed.
  -- On success we discard the captured text; on failure we fold it
  -- into the structured error so the caller can see what GHC saw.
  (attempt, capturedStderr) <- withCapturedStderr $
    try $ withSystemTempDirectory "hie-fuzz-lib-" $ \tmp -> do
    GHC.runGhc (Just libdir) $ do
      dflags0 <- GHC.getSessionDynFlags
      let envArgs = case scPackageEnv cfg of
            Nothing -> []
            Just p  -> ["-package-env", p]
          -- `-w` suppresses GHC's warning output. Without it, warnings
          -- emitted while typechecking the user's file leak to stderr
          -- and bleed into the mutated-source bytes when callers
          -- capture `2>&1` (e.g. tests/run.sh in MODE=typecheck).
          -- The shell-out compileToHie path already runs ghc with
          -- stderr captured separately, so this divergence is
          -- compileToHieRich-specific.
          --
          -- These flags live *after* `scExtraGhcArgs` (last-flag-wins)
          -- so a project that puts `-Wall` or `-Wunused-packages` in
          -- its cabal `ghc-options` can't re-enable what we just
          -- silenced.
          -- `-fdefer-type-errors` / `-fdefer-typed-holes` turn type
          -- errors into runtime exceptions so the GHC API still
          -- produces a typechecked module (and HIE) on marginally
          -- type-erroneous files. This lets hie-fuzz mutate the
          -- valid functions in a file even when one definition has
          -- a stale type signature.
          extraArgs = envArgs ++ scExtraGhcArgs cfg
                   ++ ["-w", "-Wno-unused-packages"
                      , "-fdefer-type-errors", "-fdefer-typed-holes"]
          located   = map (mkGeneralLocated "<hie-fuzz>") extraArgs
      -- Apply -package-env / -XLanguageExtension / -package etc. through
      -- the official flag parser so they go through the same code path
      -- the shell-out compile uses. Unknown flags become `DriverFailed`.
      logger <- GHC.getLogger
      (dflags1, _leftover, _warns) <-
        GHC.parseDynamicFlags logger dflags0 located
      let dflags2 = dflags1
            { GHC.hieDir       = Just tmp
            , GHC.backend      = GHC.noBackend
            , GHC.ghcLink      = GHC.NoLink
            , GHC.importPaths  = GHC.importPaths dflags1 ++ scIncludeDirs cfg
            }
          dflagsWithHie = DynFlags.gopt_set dflags2 GHC.Opt_WriteHie
      _ <- GHC.setSessionDynFlags dflagsWithHie
      tgt <- GHC.guessTarget srcPath Nothing Nothing
      GHC.setTargets [tgt]
      _  <- GHC.load GHC.LoadAllTargets
      mg <- GHC.getModuleGraph
      case GHC.mgModSummaries mg of
        []     -> pure (Left (GhcApiFailed "no modules in graph"))
        (ms:_) -> do
          pm <- GHC.parseModule ms
          tm <- GHC.typecheckModule pm
          let (tcg, _) = GHC.tm_internals_ tm
          hsc <- GHC.getSession
          let hiePath = tmp </> takeBaseName srcPath ++ ".hie"
          ok <- liftIO (doesFileExist hiePath)
          if not ok
            then pure (Left (HieFileMissing hiePath))
            else do
              hf <- liftIO (loadHieFile hiePath)
              pure (Right (CompiledModule hf srcBytes hsc tcg))
  case attempt :: Either SomeException (Either DriverError CompiledModule) of
    Left e  -> pure (Left (GhcApiFailed (withCapturedNote capturedStderr (show e))))
    Right (Left e) -> case e of
      GhcApiFailed msg -> pure (Left (GhcApiFailed (withCapturedNote capturedStderr msg)))
      _                -> pure (Left e)
    Right (Right r) -> pure (Right r)
  where
    trimEnd = reverse . dropWhile (`elem` ['\n', '\r', ' ']) . reverse
    withMaybeCwd Nothing   act = act
    withMaybeCwd (Just d)  act = withCurrentDirectory d act
    -- Append the captured stderr to a failure message when there's
    -- anything to add. Stripped of trailing whitespace so a clean
    -- "no stderr" path doesn't render as "...\n\n".
    withCapturedNote captured msg =
      let trimmed = reverse (dropWhile (`elem` ['\n',' ','\t','\r']) (reverse captured))
      in if null trimmed then msg
         else msg <> "\nstderr from GHC API:\n" <> trimmed
