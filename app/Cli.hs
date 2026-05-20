{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-deprecations #-}
module Main (main) where

import Control.Exception (try, SomeException)
import Control.Monad (foldM, forM, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import qualified Data.Text as T
import Data.Text (Text)
import Data.Maybe (fromMaybe, maybeToList)
import Data.List (nub, sortBy, find, isPrefixOf, isSuffixOf)
import Data.Ord (comparing, Down(..))

import qualified Distribution.PackageDescription as Cabal
import Distribution.Simple.PackageDescription (readGenericPackageDescription)
#if MIN_VERSION_Cabal(3,14,0)
import Distribution.Utils.Path (makeSymbolicPath)
#endif
import Distribution.Pretty (prettyShow)
import Distribution.Compiler (PerCompilerFlavor(..))
import qualified Distribution.Verbosity as Verbosity
import System.Directory
  (doesDirectoryExist, listDirectory, getModificationTime, makeAbsolute
  , getTemporaryDirectory, createDirectoryIfMissing, getCurrentDirectory)
import System.IO.Temp (withSystemTempDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode(..), exitFailure)
import System.FilePath ((</>), takeFileName, takeDirectory, takeBaseName, makeRelative)
import System.IO (hPutStrLn, stderr, stdout)
import System.Process (readCreateProcessWithExitCode, proc, CreateProcess(..))
import System.Random (StdGen, mkStdGen, newStdGen, randomR, split)
import Text.Read (readMaybe)

import GHC.Iface.Ext.Types
  ( HieFile(..), HieASTs(..), HieAST(..), NodeInfo(..), SourcedNodeInfo(..)
  , NodeAnnotation(..), NodeOrigin(..) )
import GHC.Data.FastString (unpackFS)
import GHC.Types.Name (Name, nameOccName, nameModule_maybe)
import GHC.Types.Name.Occurrence (occNameString)
import qualified GHC.Types.SrcLoc
import GHC.Types.SrcLoc
  ( srcSpanStartLine, srcSpanStartCol, srcSpanEndLine, srcSpanEndCol
  , containsSpan )
import GHC.Unit.Module (moduleNameString, moduleName)

import HieFuzz
  ( Config(..), Mode(..), MutateError(..)
  , defaultConfig, mutateFile
  , Prepared, prepareForMutationWith, preparedFunctionNames
  , preparedHoleCount, preparedModuleName, mutatePrepared
  , ProjectCandidates, emptyProjectCandidates, buildProjectCandidates )
import HieFuzz.Driver
  (compileToHie, SessionConfig(..), defaultSessionConfig
  , DriverError(..))
import HieFuzz.Imports (unqualifiedImports)
import HieFuzz.Walk
  (Hole(..), HoleKind(..), findFunctionSpan, findHoles, listFunctionNames)


main :: IO ()
main = do
  rawArgs   <- getArgs
  debug     <- (== Just "1") <$> lookupEnv "HIE_FUZZ_DEBUG"
  case rawArgs of
    -- `--list INPUT.hs`: print every top-level function name in
    -- INPUT.hs, one per line. Useful for shell loops that fuzz an
    -- entire module without the user having to enumerate targets.
    ("--list":rest) -> case rest of
      [path] -> listFunctions path
      _      -> usage >> exitFailure
    _ -> case parseArgs rawArgs of
      Just args -> do
        validateArgs args
        case aSweep args of
          Just dir -> runSweep dir args (resolveHoogleUrl args)
          Nothing
            | debug     -> dumpHoles args
            | otherwise -> run args Fresh (resolveHoogleUrl args)
      Nothing       -> usage >> exitFailure

-- | Reject argument combinations that are nonsensical. Currently:
-- `--out-dir` only makes sense under `--sweep`, and `--compact`
-- conflicts with it (the files are meant to be patch-applicable).
validateArgs :: Args -> IO ()
validateArgs args = case (aOutDir args, aSweep args, aDiff args) of
  (Just _, Nothing, _) ->
    hPutStrLn stderr "hie-fuzz: --out-dir is only valid with --sweep"
      >> exitFailure
  (Just _, Just _,  Just False) ->
    hPutStrLn stderr "hie-fuzz: --out-dir conflicts with --compact"
      >> exitFailure
  _ -> pure ()

-- | `--hoogle-url URL` overrides; otherwise the public default.
resolveHoogleUrl :: Args -> String
resolveHoogleUrl args = fromMaybe "https://hoogle.haskell.org" (aHoogleUrl args)

-- | CLI flags:
--   --seed N             deterministic mutation
--   --hole-index K       try only the K-th hole (skips shuffle); for coverage
--   --cabal DIR          load a cabal project's package env from DIR
--   --include-dir DIR    `ghc -i<dir>`, repeatable
--   --ghc-arg FLAG       append a literal flag to the ghc invocation, repeatable
data Args = Args
  { aSource     :: !FilePath
  , aFunction   :: !String
  , aOutput     :: !(Maybe FilePath)
  , aSeed       :: !(Maybe Int)
  , aHole       :: !(Maybe Int)
  , aCabalDir   :: !(Maybe FilePath)
  , aIncludeDirs :: ![FilePath]
  , aGhcArgs    :: ![String]
  , aChain      :: !Int
  , aSweep      :: !(Maybe FilePath)
  , aPerFunction :: !Int
  , aDiff       :: !(Maybe Bool)
    -- ^ Output-format override. `Nothing` means "use the mode-specific
    -- default": `--sweep` defaults to unified-diff output (each unique
    -- mutation is an independently-applicable patch); single-file `run`
    -- defaults to the full mutated source. `Just True` forces unified
    -- diff (`--diff`); `Just False` forces the legacy form (`--compact`
    -- in sweep mode = `before  =>  after` summary; in run mode = the
    -- full mutated file).
  , aHoogleUrl  :: !(Maybe String)
    -- ^ Override the Hoogle URL. `Nothing` falls back to the public
    -- `hoogle.haskell.org` instance.
  , aOutDir     :: !(Maybe FilePath)
    -- ^ `--out-dir DIR`: under `--sweep`, write each function's
    -- unified diffs to `<DIR>/<Module>.<fn>.diff` (or `.<N>.diff`
    -- for the 2nd, 3rd… mutations) instead of dumping them to
    -- stdout. Only meaningful with `--sweep`; rejected at startup
    -- otherwise. Implies `--diff` semantics; `--compact` is rejected.
  , aAutoImport :: !Bool
    -- ^ `--auto-import`: allow project-HIE candidates from modules
    -- the source doesn't currently import. The mutation patch will
    -- inject an `import qualified <Mod>` line and splice as
    -- `<Mod>.<name>`. Off by default — keeps every mutation a local
    -- edit unless the user opts in.
  }

parseArgs :: [String] -> Maybe Args
parseArgs = go emptyArgs []
  where
    emptyArgs = Args "" "" Nothing Nothing Nothing Nothing [] [] 1 Nothing 5 Nothing Nothing Nothing False
    go a pos [] = build a (reverse pos)
    go a pos ("--seed":n:rest)        | Just s <- readMaybe n =
      go a { aSeed = Just s } pos rest
    go a pos ("--hole-index":n:rest)  | Just k <- readMaybe n =
      go a { aHole = Just k } pos rest
    go a pos ("--cabal":d:rest)       = go a { aCabalDir   = Just d } pos rest
    go a pos ("--include-dir":d:rest) = go a { aIncludeDirs = aIncludeDirs a ++ [d] } pos rest
    go a pos ("--ghc-arg":g:rest)     = go a { aGhcArgs     = aGhcArgs a ++ [g] } pos rest
    go a pos ("--chain":n:rest)       | Just k <- readMaybe n, k >= 1 =
      go a { aChain = k } pos rest
    go a pos ("--sweep":d:rest)       = go a { aSweep = Just d } pos rest
    go a pos ("--per-function":n:rest) | Just k <- readMaybe n, k >= 1 =
      go a { aPerFunction = k } pos rest
    go a pos ("--diff":rest)          = go a { aDiff = Just True  } pos rest
    go a pos ("--compact":rest)       = go a { aDiff = Just False } pos rest
    go a pos ("--hoogle-url":u:rest)  = go a { aHoogleUrl = Just u } pos rest
    go a pos ("--out-dir":d:rest)     = go a { aOutDir    = Just d } pos rest
    go a pos ("--auto-import":rest)   = go a { aAutoImport = True } pos rest
    go a pos (x:rest)                 = go a (x:pos) rest
    build a pos = case (aSweep a, pos) of
      (Just _,  [])             -> Just a
      (Nothing, [src, fn])      -> Just a { aSource = src, aFunction = fn }
      (Nothing, [src, fn, out]) -> Just a { aSource = src, aFunction = fn, aOutput = Just out }
      _                         -> Nothing

usage :: IO ()
usage = hPutStrLn stderr $ unlines
  [ "usage: hie-fuzz [opts] INPUT.hs FUNCTION_NAME [OUTPUT.hs]"
  , "       hie-fuzz --list INPUT.hs"
  , "       hie-fuzz --sweep DIR [--per-function N] [opts]"
  , "options:"
  , "  --seed N           deterministic mutation"
  , "  --hole-index K     exercise only the K-th hole (coverage)"
  , "  --cabal DIR        load cabal project package-env from DIR"
  , "  --include-dir DIR  ghc -i<dir>, repeatable"
  , "  --ghc-arg FLAG     append a literal flag to ghc, repeatable"
  , "  --chain N          apply N mutations in sequence (default 1)"
  , "  --list             print every top-level function name in INPUT.hs"
  , "  --sweep DIR        walk DIR for .hs files; mutate every function;"
  , "                     print a structured report grouped by module"
  , "  --per-function N   how many mutation attempts per function during"
  , "                     --sweep (default 5); unique diffs are deduplicated"
  , "  --diff             emit a git-style unified diff against the original"
  , "                     instead of the full mutated file. (Default for"
  , "                     --sweep. In single-file mode, opts in; without it"
  , "                     run mode emits the full mutated source.)"
  , "  --compact          opt OUT of unified-diff output. In --sweep mode"
  , "                     this restores the compact `before  =>  after` form."
  , "  --hoogle-url URL   Hoogle instance to query"
  , "                     (default https://hoogle.haskell.org)"
  , "  --out-dir DIR      under --sweep, write each diff to"
  , "                     <DIR>/<Module>.<fn>.diff (numbered .2.diff,"
  , "                     .3.diff... when a function has multiple"
  , "                     mutations); implies --diff."
  , "  --auto-import      allow mutations that add a new"
  , "                     `import qualified Mod` line when picking a"
  , "                     project-HIE candidate from a module the"
  , "                     source doesn't already import. Off by default"
  , "                     because mutations then touch the import block,"
  , "                     not just the function body."
  ]

-- | Compile INPUT.hs (with the same default + cabal-fallback logic the
-- mutation path uses) and print every top-level FunBind name, one per
-- line. Intended for shell loops:
--
--     for fn in $(hie-fuzz --list src/Mod.hs); do
--       hie-fuzz src/Mod.hs "$fn"
--     done
listFunctions :: FilePath -> IO ()
listFunctions path = do
  let fakeArgs = (defaultArgs path) { aSource = path }
  session <- resolveSession fakeArgs
  r0 <- compileToHie session path
  r  <- case r0 of
    Left (GhcCompileFailed {}) -> do
      fb <- resolveCabalFallback fakeArgs
      case fb of
        Just s  -> compileToHie s path
        Nothing -> pure r0
    _ -> pure r0
  case r of
    Left e         -> hPutStrLn stderr (renderDriverError e) >> exitFailure
    Right (hf, _)  -> mapM_ putStrLn (listFunctionNames hf)

-- | The defaults `Args` would have when no flags / extra args are given;
-- used by `listFunctions` so we can reuse `resolveSession` etc.
defaultArgs :: FilePath -> Args
defaultArgs src = Args
  { aSource      = src
  , aFunction    = ""
  , aOutput      = Nothing
  , aSeed        = Nothing
  , aHole        = Nothing
  , aCabalDir    = Nothing
  , aIncludeDirs = []
  , aGhcArgs     = []
  , aChain       = 1
  , aSweep       = Nothing
  , aPerFunction = 5
  , aDiff        = Nothing
  , aHoogleUrl   = Nothing
  , aOutDir      = Nothing
  , aAutoImport  = False
  }

-- | `--sweep DIR`: walk DIR for `.hs` files; for each, enumerate top-level
-- functions and run `--per-function N` mutation attempts. Emit a report
-- grouped by module with one line per unique mutation diff. Designed to
-- replace the shell loops users have been writing around `--list`.
--
-- Reproducibility: when `--seed S` is given the report is deterministic.
-- Without it we start from seed 0 so reports diff cleanly between runs.
runSweep :: FilePath -> Args -> String -> IO ()
runSweep root0 args hoogleUrl = do
  root <- makeAbsolute root0
  case aOutDir args of
    Just dir -> createDirectoryIfMissing True dir
    Nothing  -> pure ()
  files <- walkHaskellFiles root
  -- Build the project-wide HIE-derived candidate index once at
  -- sweep start. The HIE walk loads every `*.hie` under
  -- `dist-newstyle` (or the explicit `--cabal DIR`). For projects
  -- with hundreds of modules this takes a few seconds; amortised
  -- across the sweep, the cost is negligible.
  projCands <- resolveProjectCandidates args
  let baseGen = mkStdGen (fromMaybe 0 (aSeed args))
  (_, totalMuts, totalNoMut, totalSkipped) <-
    foldM (step root projCands) (baseGen, 0 :: Int, 0 :: Int, 0 :: Int) files
  putStrLn ""
  putStrLn $ "TOTALS: mutations=" <> show totalMuts
          <> " no-mutation-funcs=" <> show totalNoMut
          <> " skipped-files=" <> show totalSkipped
          <> " (total-files=" <> show (length files) <> ")"
  where
    step root projCands (gen, mutAcc, noMutAcc, skipAcc) path = do
      let (gFile, gNext) = split gen
      (m, nm, sk) <- sweepFile args projCands hoogleUrl root path gFile
      pure (gNext, mutAcc + m, noMutAcc + nm, skipAcc + sk)

-- | Walk `<dir>/dist-newstyle` for `.hie` files and build the
-- project-wide candidate index. `dir` is the explicit `--cabal DIR`
-- when present, else the auto-detected cabal root for the source
-- (falling back to the current working dir).
resolveProjectCandidates :: Args -> IO ProjectCandidates
resolveProjectCandidates args = do
  mRoot <- case aCabalDir args of
    Just d  -> pure (Just d)
    Nothing -> case aSweep args of
      Just dir -> findCabalRoot dir
      Nothing  -> pure Nothing
  case mRoot of
    Nothing  -> pure emptyProjectCandidates
    Just dir -> do
      let dist = dir </> "dist-newstyle"
      -- Discover the home package of the sweep root (or `--cabal DIR`)
      -- and its declared `build-depends`. Any HIE file under
      -- dist-newstyle that belongs to a package NOT in that set is
      -- skipped: auto-importing such a module would emit
      -- `Could not find module 'Mod'` from GHC because the source's
      -- home package doesn't actually depend on it.
      allowedPkgs <- resolveAllowedPackages args dir
      hPutStrLn stderr ("hie-fuzz: indexing project HIE files under " <> dist
                     <> " (" <> show (Set.size allowedPkgs) <> " allowed packages)...")
      -- Library-component-only filter: cabal lays out the dist tree as
      --   <pkg>-<ver>/build/...                <- library
      --   <pkg>-<ver>/t/<test>/build/...      <- test-suite
      --   <pkg>-<ver>/x/<exe>/build/...       <- executable
      --   <pkg>-<ver>/l/<sublib>/build/...    <- sub-library
      -- We only auto-import from the library component because the
      -- other components either aren't reachable from another
      -- package's library at all (test-suites, executables) or
      -- require special `<pkg>:<sublib>` build-depends syntax that
      -- our naive `targetBuildDepends` parse doesn't catch
      -- (sub-libraries). Tighter than strictly necessary, but a
      -- mutation that fails to compile because of an unimportable
      -- test-suite module is the kind of false positive we're trying
      -- to eliminate here.
      let keep = if Set.null allowedPkgs
                   then const True   -- couldn't determine deps; trust everything
                   else \p -> isLibraryComponent p
                          && case packageOfHiePath p of
                               Just pkg -> pkg `Set.member` allowedPkgs
                               Nothing  -> True
      cands <- buildProjectCandidates keep dist
      hPutStrLn stderr "hie-fuzz: project-HIE index ready."
      pure cands

-- | Compute the set of package names whose HIE files are safe to
-- auto-import: the source's home package plus everything in its
-- `build-depends`. Returns an empty set when the cabal file can't be
-- located or parsed; callers treat empty-set as "no filter, allow all".
resolveAllowedPackages :: Args -> FilePath -> IO (Set String)
resolveAllowedPackages args fallbackRoot = do
  -- The probe is either:
  --   - explicit `aSource`: walk up from its directory to find the
  --     nearest enclosing `*.cabal` (its home package).
  --   - `--sweep DIR`: walk up from DIR itself. Multi-package cabal
  --     projects put each component's `*.cabal` in a subdirectory of
  --     the project root, so we must start from the sweep dir, not
  --     the project root.
  --   - neither: fall back to the project root.
  absProbe <- makeAbsolute $ case aSource args of
    "" -> case aSweep args of
            Just d  -> d
            Nothing -> fallbackRoot
    s  -> s
  let probeDir = case aSource args of
        "" -> absProbe
        _  -> takeDirectory absProbe
  mCabal <- findPackageCabal probeDir
  case mCabal of
    Nothing    -> pure Set.empty
    Just cabal -> do
#if MIN_VERSION_Cabal(3,14,0)
      r <- try (readGenericPackageDescription Verbosity.silent Nothing
                  (makeSymbolicPath cabal))
#else
      r <- try (readGenericPackageDescription Verbosity.silent cabal)
#endif
      case (r :: Either SomeException Cabal.GenericPackageDescription) of
        Left _    -> pure Set.empty
        Right gpd ->
          let homePkg = Cabal.unPackageName (Cabal.pkgName (Cabal.package (Cabal.packageDescription gpd)))
              deps    = nub
                        [ Cabal.unPackageName (Cabal.depPkgName d)
                        | bi <- allBuildInfos gpd
                        , d  <- Cabal.targetBuildDepends bi
                        ]
          in pure (Set.fromList (homePkg : deps))

-- | Extract the package name from a `dist-newstyle/build/<arch>/<ghc>/<pkg>-<ver>/...`
-- path. Returns the bare `<pkg>` (the version suffix is stripped).
-- Returns `Nothing` for paths that don't conform to that shape.
packageOfHiePath :: FilePath -> Maybe String
packageOfHiePath path =
  case break (== "dist-newstyle") (segments path) of
    (_, _ : _build : _arch : _ghc : pkgVer : _) -> Just (stripVersion pkgVer)
    _                                            -> Nothing

-- | A `dist-newstyle/build/<arch>/<ghc>/<pkg>-<ver>/<component>/...`
-- path is a library iff `<component>` is `build`. Sub-library, test,
-- executable, and benchmark components live under `l/`, `t/`, `x/`,
-- and `b/` instead.
isLibraryComponent :: FilePath -> Bool
isLibraryComponent path =
  case break (== "dist-newstyle") (segments path) of
    (_, _ : _build : _arch : _ghc : _pkgVer : "build" : _) -> True
    _                                                       -> False

-- Shared helpers for the two dist-newstyle path predicates above.
segments :: FilePath -> [String]
segments []  = []
segments xs  = case break (== '/') xs of
                 (a, [])     -> [a | not (null a)]
                 (a, _:rest) -> (if null a then [] else [a]) ++ segments rest

-- "hydra-tx-2.1.0" -> "hydra-tx". The trailing "-<digits/dots>" is the
-- cabal version; preceding hyphens are part of the package name.
stripVersion :: String -> String
stripVersion s = case reverse (splitOnChar '-' s) of
  (v:rest) | isVersion v, not (null rest) ->
               intercalateStr "-" (reverse rest)
  _ -> s
  where
    isVersion str = not (null str) && all (\c -> c == '.' || (c >= '0' && c <= '9')) str
    splitOnChar ch str = case break (== ch) str of
      (a, [])       -> [a]
      (a, _:rest')  -> a : splitOnChar ch rest'
    intercalateStr sep = foldr1 (\a b -> a ++ sep ++ b)

-- | Process one source file: probe whether it compiles, list its
-- top-level functions, and run `aPerFunction` mutations per function.
-- Returns (mutations-emitted, functions-with-no-mutation).
--
-- The file is compiled exactly once via `prepareForMutation` and the
-- result is reused across all functions and all mutation attempts on
-- this file — see the R1 roadmap item.
-- | Returns `(mutations, no-mutation-funcs, skipped)`. `skipped` is 1
-- when the file couldn't be compiled or prepared (and thus no
-- mutations were attempted at all), else 0.
sweepFile :: Args -> ProjectCandidates -> String -> FilePath -> FilePath -> StdGen -> IO (Int, Int, Int)
sweepFile args projCands hoogleUrl root path gen0 = do
  mSession <- pickSession (args { aSource = path })
  case mSession of
    Nothing -> do
      -- Surface the failure that pickSession swallowed. Without this
      -- diagnostic, every file in a broken cabal project silently
      -- contributes (0,0) to the totals — `TOTALS: mutations=0`
      -- with no clue *why*.
      lastErr <- diagnoseSessionFailure (args { aSource = path })
      hPutStrLn stderr ("hie-fuzz [sweep]: skipping " <> path <> ": " <> lastErr)
      pure (0, 0, 1)
    Just session -> do
      r <- prepareForMutationWith projCands session path
      case r of
        Left e -> do
          hPutStrLn stderr ("hie-fuzz [sweep]: skipping " <> path <> ": " <> renderMutateError e)
          pure (0, 0, 1)
        Right prep -> do
          let funcs = preparedFunctionNames prep
          if null funcs
            then pure (0, 0, 0)
            else do
              putStrLn (sectionHeader root path)
              orig <- BS.readFile path
              (m, nm) <- foldFunc orig session prep gen0 funcs (0, 0)
              pure (m, nm, 0)
  where
    foldFunc _    _   _    _   []     acc = pure acc
    foldFunc orig ses prep gen (f:fs) (m, nm) = do
      let (gF, gNext) = split gen
      (m', nm') <- sweepFunc args hoogleUrl orig ses prep path f gF
      foldFunc orig ses prep gNext fs (m + m', nm + nm')

-- | Reproduce `pickSession`'s compile attempts purely to surface the
-- failure as a user-readable string. Used by `sweepFile` to explain
-- silent skips. We prefer the *last* failure (the cabal-mode retry's
-- error) since that's the one closer to the user's expected setup.
diagnoseSessionFailure :: Args -> IO String
diagnoseSessionFailure args = do
  session0 <- resolveSession args
  r0 <- compileToHie session0 (aSource args)
  case r0 of
    Right _ -> pure "(compile succeeded on retry — likely a race)"
    Left e0 | Nothing <- aCabalDir args -> do
      fb <- resolveCabalFallback args
      case fb of
        Nothing -> pure (renderDriverError e0)
        Just s  -> do
          r1 <- compileToHie s (aSource args)
          case r1 of
            Right _ -> pure "(compile succeeded on retry — likely a race)"
            Left e1 -> pure (renderDriverError e1)
    Left e0 -> pure (renderDriverError e0)

-- | Resolve the session that successfully compiles `aSource args`.
-- Tries `resolveSession` first (no auto-cabal). On a GHC compile failure
-- with no explicit --cabal, falls back to `resolveCabalFallback`.
-- Returns Nothing if neither succeeds.
pickSession :: Args -> IO (Maybe SessionConfig)
pickSession args = do
  session0 <- resolveSession args
  r0 <- compileToHie session0 (aSource args)
  case r0 of
    Right _ -> pure (Just session0)
    Left (GhcCompileFailed {}) | Nothing <- aCabalDir args -> do
      fb <- resolveCabalFallback args
      case fb of
        Nothing -> pure Nothing
        Just s  -> do
          r1 <- compileToHie s (aSource args)
          case r1 of
            Right _ -> pure (Just s)
            Left _  -> pure Nothing
    Left _ -> pure Nothing

-- | Result of probing one function's holes for mutations. R5 surfaces
-- the dead/live counts in the per-function report so dead holes — sites
-- with no viable candidate — are visible.
data FuncReport = FuncReport
  { frUniqueDiffs :: !(Map.Map (Text, Text) ByteString)
    -- ^ Distinct (before, after) line pairs observed → the full mutated
    -- bytes that produced them (one representative per unique diff).
    -- The bytes are used by `--diff` mode to emit a real unified diff;
    -- non-diff mode only needs the keys.
  , frLiveHoles   :: !Int
    -- ^ Holes that produced *some* mutation (whether a new unique diff
    -- or a duplicate of one already seen). A measure of breadth.
  , frDeadHoles   :: !Int
    -- ^ Holes that returned `NoApplicableMutation` for every attempt.
  , frTotalHoles  :: !Int
    -- ^ `findHoles` count. `frLiveHoles + frDeadHoles` may be less than
    -- this if we hit the unique-mutations target and short-circuited.
  }

-- | Run mutations against FN inside PREP until we collect `--per-function`
-- distinct diffs OR run out of holes. R7: the budget is N unique
-- mutations, not N attempts; R5: count dead holes alongside.
sweepFunc
  :: Args -> String -> ByteString -> SessionConfig -> Prepared -> FilePath
  -> String -> StdGen -> IO (Int, Int)
sweepFunc args hoogleUrl orig session prep srcPath fn gen0 = do
  let cfg = (defaultConfig fn)
        { cfgHoogleUrl  = hoogleUrl
        , cfgSession    = session
        , cfgAutoImport = aAutoImport args
        }
  report <- collectDiffs cfg orig prep (aPerFunction args) gen0
  let diffs = frUniqueDiffs report
  if Map.null diffs
    then do
      putStrLn ("  " <> fn <> "  : (no mutation; "
                <> "holes=" <> show (frTotalHoles report)
                <> " dead=" <> show (frDeadHoles report) <> ")")
      pure (0, 1)
    else do
      -- Sweep defaults to unified-diff output (each mutation is a
      -- standalone patch); `--compact` switches to the `before  =>  after`
      -- summary form. `--out-dir` (validated to be sweep+diff only)
      -- writes each diff to a file under DIR instead of stdout.
      --
      -- Sweep auto-absolutises paths via `makeAbsolute`, but the
      -- diff label is taken relative to the user's CWD so the
      -- resulting `a/<path>` matches what they'd type if they were
      -- standing where they invoked the tool. `patch -p1` then drops
      -- the `a/`, leaving an invocation-relative path that resolves
      -- directly. Falls back to a leading-slash-stripped absolute
      -- path when the source is outside the CWD.
      curDir <- getCurrentDirectory
      let labelPath = case makeRelative curDir srcPath of
            ('/':rest) -> rest
            rel        -> rel
          summary = "(holes=" <> show (frTotalHoles report)
                  <> " live="  <> show (frLiveHoles report)
                  <> " dead="  <> show (frDeadHoles report)
                  <> " mutations=" <> show (Map.size diffs) <> ")"
      case aOutDir args of
        Just dir -> do
          let modName = preparedModuleName prep
              bytesList = Map.elems diffs
          names <- writeDiffsToDir dir modName fn labelPath orig bytesList
          putStrLn ("  " <> fn <> "  " <> summary
                    <> "  wrote: " <> commaList names)
        Nothing ->
          if fromMaybe True (aDiff args)
            then do
              -- Emit one unified diff per unique mutation. Each diff is
              -- self-contained and applies independently against the
              -- original.
              putStrLn ("# " <> fn <> " " <> summary)
              mapM_ (\bytes -> do
                        d <- mkUnifiedDiff labelPath orig bytes
                        BS.hPutStr stdout d)
                    (Map.elems diffs)
            else do
              putStrLn ("  " <> fn <> " : " <> summary)
              mapM_ (\(b, a) -> putStrLn ("    " <> T.unpack b <> "  =>  " <> T.unpack a))
                    (Map.keys diffs)
      pure (Map.size diffs, 0)
  where
    commaList []     = "(none)"
    commaList [x]    = x
    commaList (x:xs) = x <> ", " <> commaList xs

-- | Walk the shuffled hole indices, calling `mutatePrepared` (which
-- reuses the compiled HIE) for each. Stop early once we've accumulated
-- N distinct diffs OR exhausted every hole.
--
-- Tracks dead vs live counts so the report can show coverage. Errors
-- other than `NoApplicableMutation` are skipped silently — a transient
-- `HoogleFailed` on one hole shouldn't poison the whole function's
-- budget — but they don't count toward dead either.
collectDiffs
  :: Config -> ByteString -> Prepared -> Int -> StdGen
  -> IO FuncReport
collectDiffs cfg orig prep target gen0 =
  let total = case preparedHoleCount (cfgFunction cfg) prep of
        Just n  -> n
        Nothing -> 0
      idxOrder = shuffleList gen0 [0 .. total - 1]
  in go idxOrder gen0 Map.empty 0 0 total
  where
    go [] _ acc live dead total = pure (FuncReport acc live dead total)
    go (i:is) gen acc live dead total
      | Map.size acc >= target = pure (FuncReport acc live dead total)
      | otherwise = do
          let (gI, gNext) = split gen
              cfg'        = cfg { cfgOnlyHole = Just i }
          r <- mutatePrepared cfg' gI prep
          case r of
            Left NoApplicableMutation ->
              go is gNext acc live (dead + 1) total
            Left _ ->
              go is gNext acc live dead total
            Right mutated -> case extractDiff orig mutated of
              Nothing -> go is gNext acc (live + 1) dead total
              Just dp -> go is gNext
                            (Map.insertWith (\_ old -> old) dp mutated acc)
                            (live + 1) dead total

-- | Fisher-Yates pick-and-remove on a finite list. Used by `collectDiffs`
-- to randomise hole-iteration order so consecutive attempts don't keep
-- targeting the same first-shuffled hole when the unique-mutations
-- budget is small.
shuffleList :: StdGen -> [a] -> [a]
shuffleList _ [] = []
shuffleList g xs =
  let n      = length xs
      (i, g') = randomR (0, n - 1) g
      (l, r) = splitAt i xs
  in case r of
       []      -> l
       (h:t)   -> h : shuffleList g' (l ++ t)

-- | Reduce a (before, after) ByteString pair to the changed run of
-- lines, joined with " | " for the report. Returns Nothing for an
-- identical pair. Since `splice` modifies a contiguous byte range, the
-- changed lines always form a single contiguous block.
extractDiff :: ByteString -> ByteString -> Maybe (Text, Text)
extractDiff a b
  | a == b = Nothing
  | otherwise =
      let la         = BC.lines a
          lb         = BC.lines b
          (la1, lb1) = dropCommonPrefix la lb
          (la2, lb2) = dropCommonSuffix la1 lb1
      in case (la2, lb2) of
           ([], []) -> Nothing
           _        -> Just (joinLines la2, joinLines lb2)
  where
    joinLines = T.intercalate " | " . map (T.strip . T.pack . BC.unpack)

    dropCommonPrefix (x:xs) (y:ys) | x == y = dropCommonPrefix xs ys
    dropCommonPrefix xs ys = (xs, ys)

    dropCommonSuffix xs ys =
      let (xs', ys') = dropCommonPrefix (reverse xs) (reverse ys)
      in (reverse xs', reverse ys')

-- | Walk DIR recursively, returning every `.hs` file. Skips common
-- build/vendor directories and any dotted directory.
walkHaskellFiles :: FilePath -> IO [FilePath]
walkHaskellFiles dir = do
  entries <- listDirectory dir
  results <- mapM handle entries
  pure (concat results)
  where
    handle e = do
      let full = dir </> e
      isDir <- doesDirectoryExist full
      if isDir
        then if skipDir e then pure [] else walkHaskellFiles full
        else if isHaskellFile e then pure [full] else pure []

    isHaskellFile e =
      ".hs" `isSuffixOf` e
        && not (".hs-boot" `isSuffixOf` e)
        && not (".lhs"     `isSuffixOf` e)

    skipDir e =
      e `elem`
        [ "dist-newstyle", "dist", ".stack-work", ".cabal-sandbox"
        , "node_modules", "result", "_build" ]
      || "." `isPrefixOf` e

sectionHeader :: FilePath -> FilePath -> String
sectionHeader root path =
  let bar = replicate 65 '='
      rel = makeRelative root path
  in bar <> "\nMODULE: " <> rel <> "\n" <> bar

-- | Write each unique mutation as `<dir>/<Module>.<fn>.diff`; for the
-- 2nd, 3rd… mutation of the same function use `<Module>.<fn>.2.diff`,
-- `<Module>.<fn>.3.diff`, etc. Returns the base names written (in
-- order), so the caller can log them.
writeDiffsToDir
  :: FilePath          -- ^ output directory (already created)
  -> String            -- ^ dotted module name, e.g. "Hydra.Tx.Compat"
  -> String            -- ^ function name
  -> FilePath          -- ^ source-path label used inside the diff
  -> ByteString        -- ^ original source bytes
  -> [ByteString]      -- ^ mutated source bytes, one per unique diff
  -> IO [FilePath]
writeDiffsToDir dir modName fn labelPath orig bytesList =
  mapM emit (zip [1 :: Int ..] bytesList)
  where
    base = modName <> "." <> fn
    emit (n, bytes) = do
      let name = if n == 1 then base <> ".diff"
                           else base <> "." <> show n <> ".diff"
      d <- mkUnifiedDiff labelPath orig bytes
      BS.writeFile (dir </> name) d
      pure name

-- | Produce a unified diff (git-style) comparing `orig` against `new` for
-- the named source. Shells out to the system `diff -u`; uses
-- `--label a/<path>` and `--label b/<path>` so the resulting hunk is
-- applicable via `git apply` / `patch -p1` against the original tree.
mkUnifiedDiff :: FilePath -> ByteString -> ByteString -> IO ByteString
mkUnifiedDiff path orig new =
  withSystemTempDirectory "hie-fuzz-diff-" $ \tmp -> do
    let a = tmp </> "a"
        b = tmp </> "b"
    BS.writeFile a orig
    BS.writeFile b new
    -- `diff` returns exit 1 when files differ; that's expected here.
    -- We don't preface with `diff --git a/... b/...`: a vanilla `--- a/`
    -- / `+++ b/` pair is enough for `git apply -p1` and `patch -p1`.
    (_, out, _) <- readCreateProcessWithExitCode
      (proc "diff"
        [ "-u"
        , "--label", "a/" ++ path
        , "--label", "b/" ++ path
        , a, b ])
      ""
    pure (BC.pack out)

run :: Args -> Mode -> String -> IO ()
run args mode hoogleUrl = do
  let src  = aSource args
      fn   = aFunction args
      mOut = aOutput args
  session <- resolveSession args
  let mkCfg s = (defaultConfig fn)
        { cfgMode       = mode
        , cfgHoogleUrl  = hoogleUrl
        , cfgOnlyHole   = aHole args
        , cfgSession    = s
        , cfgAutoImport = aAutoImport args
        }
  gen <- initialGen (aSeed args)
  -- Chain mode: re-invoke mutateFile N times, feeding each iteration's
  -- output back as the next input via a temp file. The final emission is
  -- the cumulative result. Iterations after the first stop early on any
  -- driver/Hoogle error (since chain output value drops sharply).
  result <- runChain (mkCfg session) src (aChain args) gen
  -- If the initial (no-cabal) compile failed with a GHC error AND the
  -- user didn't pass --cabal explicitly, try auto-detecting an
  -- enclosing cabal project and retry.
  result' <- case result of
    Left (DriverFailed (GhcCompileFailed {})) -> do
      fallback <- resolveCabalFallback args
      case fallback of
        Nothing       -> pure result
        Just session' -> do
          hPutStrLn stderr "hie-fuzz: initial compile failed; retrying with auto-detected cabal project..."
          runChain (mkCfg session') src (aChain args) gen
    _ -> pure result
  case result' of
    Left e -> hPutStrLn stderr (renderMutateError e) >> exitFailure
    Right out -> do
      -- Single-file mode defaults to the full mutated source so the
      -- existing `hie-fuzz src/Foo.hs func > Foo_mutated.hs` workflow
      -- still works. `--diff` opts in to a unified-diff patch; explicit
      -- `--compact` is the same as the default here.
      emitted <- if fromMaybe False (aDiff args)
        then do
          orig <- BS.readFile src
          -- Strip leading `/` from absolute paths so the resulting
          -- `a/path` is `a/abs/...` rather than `a//abs/...`. Patches
          -- with absolute paths fail under `git apply` anyway; the
          -- stripped form applies cleanly with `patch -p1` from `/`.
          let labelPath = case src of
                ('/':rest) -> rest
                _          -> src
          mkUnifiedDiff labelPath orig out
        else pure out
      case mOut of
        Nothing -> BS.hPutStr stdout emitted
        Just o  -> BS.writeFile o emitted

-- | Apply N independent mutations in sequence, feeding each output back as
-- the next iteration's input via a temp file. Returns the cumulative
-- ByteString. N=1 is the regular single-mutation path.
--
-- The temp file uses the original module's basename (`<Mod>.hs`) so GHC
-- writes its HIE artefact with the expected name. We `removeFile` between
-- iterations to keep the slate clean for the next compile.
-- | User-facing rendering of MutateError. Specialised so the common
-- failure modes (HIE version mismatch in particular) read as a clear
-- one-line diagnosis followed by an actionable hint, instead of dumping
-- the full record.
renderMutateError :: MutateError -> String
renderMutateError me = case me of
  DriverFailed de -> renderDriverError de
  e               -> "error: " <> show e

-- | DriverError renderer. Used both by `renderMutateError` (single-file
-- mode) and directly by the listFunctions / sweep / dumpHoles paths.
renderDriverError :: DriverError -> String
renderDriverError de = case de of
  HieVersionMismatch _ found hint ->
    "error: HIE format mismatch (wrote " <> found
      <> ", expected " <> VERSION_ghc <> ").\n"
      <> "  " <> hint
  e -> "error: " <> show e

runChain :: Config -> FilePath -> Int -> StdGen -> IO (Either MutateError BS.ByteString)
runChain cfg src0 n gen0 = do
  tmpDir <- getTemporaryDirectory
  let tmpPath = tmpDir </> takeFileName src0
  go n gen0 src0 Nothing tmpPath
  where
    go 0 _   _    (Just bytes) _ = pure (Right bytes)
    go 0 _   _    Nothing      _ = Right <$> BS.readFile src0
    go k gen path mBytes tmpPath = do
      r <- mutateFile cfg gen path
      case r of
        Left NoApplicableMutation | Just bytes <- mBytes -> pure (Right bytes)
        Left e -> pure (Left e)
        Right out -> do
          let (_, gen') = split gen
          if k == 1
            then pure (Right out)
            else do
              BS.writeFile tmpPath out
              go (k - 1) gen' tmpPath (Just out) tmpPath

initialGen :: Maybe Int -> IO StdGen
initialGen = maybe newStdGen (pure . mkStdGen)

-- | Build the `SessionConfig` from the parsed Args. `--cabal DIR` adds a
-- `-package-env <file>` argument by either (a) using an existing
-- `.ghc.environment.*` file under DIR or (b) invoking `cabal build
-- --write-ghc-environment-files=always` once to materialise one.
--
-- `--include-dir` and `--ghc-arg` are appended on top of whatever cabal mode
-- produced. This keeps a single coherent shape regardless of whether the user
-- is in cabal mode or single-file mode.
-- | Build the *initial* `SessionConfig` -- the no-cabal-env one to try
-- first. If GHC fails to compile under this config, the caller should
-- retry via `resolveCabalFallback`. We don't auto-detect cabal up-front
-- because doing so would over-trigger: a standalone fixture inside a
-- cabal project's tree (e.g. hie-fuzz's own test fixtures) doesn't need
-- the package env, and trying to use it makes the build noisier and
-- slower for no gain.
resolveSession :: Args -> IO SessionConfig
resolveSession args = do
  cabalSession <- case aCabalDir args of
    Just dir -> setupCabalSession dir   -- explicit --cabal: honour it
    Nothing  -> pure defaultSessionConfig
  pure cabalSession
    { scIncludeDirs  = scIncludeDirs  cabalSession ++ aIncludeDirs args
    , scExtraGhcArgs = scExtraGhcArgs cabalSession ++ aGhcArgs    args
    }

-- | If the initial (no-cabal) compile failed AND the user didn't pass
-- `--cabal` explicitly, auto-detect an enclosing cabal project and
-- return a `SessionConfig` that uses it. Returns Nothing when no
-- enclosing project exists -- the caller should propagate the original
-- compile failure.
resolveCabalFallback :: Args -> IO (Maybe SessionConfig)
resolveCabalFallback args
  | Just _ <- aCabalDir args = pure Nothing  -- explicit already tried
  | otherwise = do
      mRoot <- findCabalRoot (aSource args)
      case mRoot of
        Nothing  -> pure Nothing
        Just dir -> do
          session <- setupCabalSession dir
          -- Cabal projects often set `default-language` and
          -- `default-extensions` in their `.cabal` file; without these,
          -- compiling a file that uses `DerivingStrategies`,
          -- `OverloadedStrings`, etc. fails at parse time. Find the
          -- package-local cabal file (closest to the source) and
          -- extract those settings.
          pkgArgs     <- collectPackageGhcArgs    (aSource args)
          autogenDirs <- collectPackageAutogenDirs (aSource args)
          pure $ Just session
            { scIncludeDirs  = scIncludeDirs  session ++ autogenDirs ++ aIncludeDirs args
            , scExtraGhcArgs = scExtraGhcArgs session ++ pkgArgs ++ aGhcArgs args
            }

-- | Walk up from the source file to the closest `*.cabal` and extract
-- the `default-language`, `default-extensions`, and `ghc-options` that
-- the package configures for its components.
--
-- Parses the package description with the real `Cabal` library, so
-- `common` stanzas are resolved and per-component overrides are honoured.
-- If `Cabal` can't parse the file (e.g. its `cabal-version` is newer
-- than the bundled library understands), falls back to a permissive
-- text scan that recovers the same three keys.
collectPackageGhcArgs :: FilePath -> IO [String]
collectPackageGhcArgs srcPath = do
  absSrc <- makeAbsolute srcPath
  mCabal <- findPackageCabal (takeDirectory absSrc)
  case mCabal of
    Nothing    -> pure []
    Just cabal -> do
      -- Cabal 3.14 (bundled with GHC 9.12) changed
      -- `readGenericPackageDescription` to take a `SymbolicPath` plus
      -- an explicit working-dir argument; pre-3.14 still uses a bare
      -- `FilePath`. CPP-guard so both compile.
#if MIN_VERSION_Cabal(3,14,0)
      r <- try (readGenericPackageDescription Verbosity.silent Nothing
                  (makeSymbolicPath cabal))
#else
      r <- try (readGenericPackageDescription Verbosity.silent cabal)
#endif
      case (r :: Either SomeException Cabal.GenericPackageDescription) of
        Right gpd -> pure (extractGhcArgsFromGpd gpd)
        Left _    -> do
          contents <- readFile cabal
          pure (parseCabalGhcArgsFallback contents)

-- | Locate the per-package Cabal autogen directories for the package
-- containing SRCPATH. Cabal writes `Paths_<pkg>.hs`,
-- `PackageInfo_<pkg>.hs`, and `cabal_macros.h` under:
--   <root>/dist-newstyle/build/<arch>/<ghc>/<pkg>-<ver>/build/autogen/
-- Without that dir on the `-i` path, GHC reports `Paths_<pkg>` as a
-- hidden module of the in-place package (because the env file makes the
-- package visible but the module is in `other-modules`, not exposed).
-- Returns [] if dist-newstyle isn't there yet -- caller treats absence
-- as "nothing to add", not as an error.
collectPackageAutogenDirs :: FilePath -> IO [FilePath]
collectPackageAutogenDirs srcPath = do
  absSrc <- makeAbsolute srcPath
  mCabal <- findPackageCabal (takeDirectory absSrc)
  case mCabal of
    Nothing -> pure []
    Just cabalPath -> do
      let pkgName = takeBaseName cabalPath
      mRoot <- findCabalRoot srcPath
      case mRoot of
        Nothing   -> pure []
        Just root -> do
          let distBuild = root </> "dist-newstyle" </> "build"
          archs <- listDirIfExists distBuild
          fmap concat . forM archs $ \arch -> do
            ghcs <- listDirIfExists (distBuild </> arch)
            fmap concat . forM ghcs $ \ghc -> do
              let base = distBuild </> arch </> ghc
              pkgDirs <- listDirIfExists base
              let matches = [ base </> p | p <- pkgDirs, matchesPkg pkgName p ]
              fmap concat . forM matches $ \pkgDir -> do
                let autogen = pkgDir </> "build" </> "autogen"
                ok <- doesDirectoryExist autogen
                pure [autogen | ok]
  where
    -- Cabal lays out dist-newstyle as `<pkg>-<version>/`. Require the
    -- separator so `hydra-node` doesn't accidentally match a
    -- hypothetical `hydra-node-extra-1.0.0/`.
    matchesPkg pkg dir =
      pkg `isPrefixOf` dir
        && case drop (length pkg) dir of
             '-':_ -> True
             _     -> False

    listDirIfExists d = do
      ok <- doesDirectoryExist d
      if ok then listDirectory d else pure []

-- | Pull every component's BuildInfo out of the GPD and union the GHC
-- flags they collectively imply. Components are: library, sub-libraries,
-- executables, test-suites, benchmarks, foreign-libs. We only consult the
-- unconditional `condTreeData` of each `CondTree`; conditional branches
-- (`if flag(foo) then ...`) aren't followed because evaluating them
-- requires flag-defaults + platform info. In practice the language /
-- extensions / warning flags hie-fuzz cares about live at the top of
-- each stanza, not inside a flag guard.
extractGhcArgsFromGpd :: Cabal.GenericPackageDescription -> [String]
extractGhcArgsFromGpd gpd =
  let bis     = allBuildInfos gpd
      langs   = nub [ l | Just l <- map Cabal.defaultLanguage bis ]
      exts    = nub (concatMap Cabal.defaultExtensions bis)
      ghcOpts = nub (concatMap ghcOptionsOf bis)
  in  [ "-X" ++ prettyShow l | l <- langs ]
   ++ [ "-X" ++ prettyShow e | e <- exts ]
   ++ ghcOpts
  where
    ghcOptionsOf bi = case Cabal.options bi of
      PerCompilerFlavor ghc _ -> ghc

allBuildInfos :: Cabal.GenericPackageDescription -> [Cabal.BuildInfo]
allBuildInfos gpd = concat
  [ [ Cabal.libBuildInfo (Cabal.condTreeData ct)
      | ct <- maybeToList (Cabal.condLibrary gpd) ]
  , [ Cabal.libBuildInfo (Cabal.condTreeData ct)
      | (_, ct) <- Cabal.condSubLibraries gpd ]
  , [ Cabal.buildInfo (Cabal.condTreeData ct)
      | (_, ct) <- Cabal.condExecutables gpd ]
  , [ Cabal.testBuildInfo (Cabal.condTreeData ct)
      | (_, ct) <- Cabal.condTestSuites gpd ]
  , [ Cabal.benchmarkBuildInfo (Cabal.condTreeData ct)
      | (_, ct) <- Cabal.condBenchmarks gpd ]
  , [ Cabal.foreignLibBuildInfo (Cabal.condTreeData ct)
      | (_, ct) <- Cabal.condForeignLibs gpd ]
  ]

-- | Find the closest `*.cabal` walking up from `dir`. Stops at the
-- first directory containing one.
findPackageCabal :: FilePath -> IO (Maybe FilePath)
findPackageCabal dir = do
  entries <- listDirectory dir
  let cabalFiles = filter (".cabal" `isSuffixOf`) entries
  case cabalFiles of
    (c:_) -> pure (Just (dir </> c))
    []    -> let parent = takeDirectory dir
             in if parent == dir then pure Nothing else findPackageCabal parent

-- | Pre-Cabal-library text scan, kept as a fallback for `.cabal` files
-- whose `cabal-version` outstrips the bundled `Cabal` library's parser.
-- Handles single-line and multi-line continuation forms for
-- `default-language`, `default-extensions`, and `ghc-options`. Doesn't
-- honour `common` stanzas or per-component overrides.
parseCabalGhcArgsFallback :: String -> [String]
parseCabalGhcArgsFallback src =
  let ls       = stripIndent (lines src)
      lang     = concatMap pickLang ls
      exts     = collectFromKey "default-extensions" (lines src)
      ghcOpts  = collectFromKey "ghc-options" (lines src)
  in concat
       [ ["-X" ++ l   | l <- lang]
       , ["-X" ++ ext | ext <- exts]
       , ghcOpts
       ]
  where
    stripIndent = map (dropWhile (\c -> c == ' ' || c == '\t'))

    pickLang ln = case stripPrefix' "default-language:" ln of
      Just rest -> [dropWhile (== ' ') (takeWhile (/= '-') rest)]
      Nothing   -> []

    stripPrefix' p s | p `isPrefixOf` s = Just (drop (length p) s)
                     | otherwise        = Nothing

-- | Multi-line key extractor used only by the fallback parser. Accepts
-- either `key: A, B, C` or `key:` followed by indented continuation lines.
collectFromKey :: String -> [String] -> [String]
collectFromKey key allLines = concat (go allLines)
  where
    go []     = []
    go (l:ls) = case stripIndent l of
      stripped
        | (key ++ ":") `isPrefixOf` stripped ->
            let inline = dropWhile (== ' ') (drop (length key + 1) stripped)
                (continuation, rest) = span isContinuation ls
                tokens = splitToks (unwords (inline : map (dropWhile (== ' ')) continuation))
            in tokens : go rest
        | otherwise -> go ls

    stripIndent = dropWhile (\c -> c == ' ' || c == '\t')

    isContinuation l = case l of
      ""    -> False
      _     ->
        let leading = takeWhile (\c -> c == ' ' || c == '\t') l
            content = dropWhile (\c -> c == ' ' || c == '\t') l
        in not (null leading)
           && not (null content)
           && not (':' `elem` takeWhile (/= ' ') content)

    splitToks s = filter (not . null)
                $ words
                $ map (\c -> if c == ',' then ' ' else c) s

-- | Track the cabal directories we've already announced so a sweep
-- doesn't spam the same line once per file. Process-local; cleared
-- per `hie-fuzz` invocation.
{-# NOINLINE announcedCabalDirs #-}
announcedCabalDirs :: IORef (Set FilePath)
announcedCabalDirs = unsafePerformIO (newIORef Set.empty)

announceCabalDir :: FilePath -> IO ()
announceCabalDir dir = do
  seen <- readIORef announcedCabalDirs
  when (not (Set.member dir seen)) $ do
    writeIORef announcedCabalDirs (Set.insert dir seen)
    hPutStrLn stderr
      ("hie-fuzz: auto-detected cabal project at " ++ dir
       ++ " (pass --cabal DIR to override)")

-- | Walk up the source file's path looking for an enclosing cabal
-- project. Prefers a `cabal.project` (multi-package) found ANYWHERE
-- up the chain over a `*.cabal` (single-package) found lower down.
-- A multi-package project's env file lives at the project root, and
-- subdirectory `*.cabal` files won't have a usable env on their own.
findCabalRoot :: FilePath -> IO (Maybe FilePath)
findCabalRoot srcPath = do
  absSrc <- makeAbsolute srcPath
  let start = takeDirectory absSrc
  -- Collect all ancestor dirs with cabal markers.
  candidates <- collect start
  -- Prefer the highest cabal.project; otherwise the lowest *.cabal.
  let pick = case [d | (d, True) <- candidates] of
        (d:_) -> Just d
        []    -> case [d | (d, False) <- candidates] of
                   (d:_) -> Just d
                   []    -> Nothing
  case pick of
    Just dir -> do
      announceCabalDir dir
      pure (Just dir)
    Nothing -> pure Nothing
  where
    -- Walks up. Returns ancestors in (lowest, ..., highest) order,
    -- tagged True iff the dir has a `cabal.project`.
    collect dir = do
      let parent = takeDirectory dir
      this <- do
        entries <- listDirectory dir
        let isCabalProject = "cabal.project" `elem` entries
            hasCabalFile   = any (".cabal" `isSuffixOf`) entries
        pure $ if isCabalProject then Just (dir, True)
               else if hasCabalFile then Just (dir, False)
               else Nothing
      rest <- if parent == dir
                then pure []
                else collect parent
      pure $ maybe rest (: rest) this

setupCabalSession :: FilePath -> IO SessionConfig
setupCabalSession rawDir = do
  dir <- makeAbsolute rawDir
  ok  <- doesDirectoryExist dir
  if not ok
    then warnAndDefault ("--cabal: not a directory: " ++ dir)
    else do
      mEnv <- findOrBuildGhcEnvironment dir
      case mEnv of
        Nothing   -> warnAndDefault ("--cabal: no ghc-environment file under " ++ dir)
        Just envP -> pure defaultSessionConfig
          { scPackageEnv = Just envP
          , scCwd        = Just dir
            -- GHC resolves the env file's relative `package-db ...`
            -- entries against its CWD, so we must run from the project
            -- root, not from hie-fuzz's own directory.
          }
  where
    warnAndDefault msg = do
      hPutStrLn stderr ("hie-fuzz warning: " ++ msg ++ " (falling back to default session)")
      pure defaultSessionConfig

-- | Locate a usable `.ghc.environment.*` file in DIR. "Usable" means the
-- file exists AND the package-dbs it references all exist on disk. A
-- stale env file -- one written by a previous build whose dist-newstyle
-- has since been removed or rebuilt with a different GHC -- is rejected.
--
-- If no usable env file is found, run `cabal build
-- --write-ghc-environment-files=always` in DIR to materialise one.
-- We deliberately do NOT pass `--only-dependencies`: that flag skips
-- the project itself, which is what creates `dist-newstyle/packagedb/
-- ghc-X.Y.Z/`. The env file's relative `package-db ...` line targets
-- exactly that directory.
findOrBuildGhcEnvironment :: FilePath -> IO (Maybe FilePath)
findOrBuildGhcEnvironment dir = do
  existing <- newestEnvFile dir
  case existing of
    Just envP -> do
      usable <- isEnvFileUsable dir envP
      if usable
        then pure (Just envP)
        else do
          hPutStrLn stderr
            ("hie-fuzz: env file " ++ envP ++ " is stale (references a missing package-db); \
             \rebuilding...")
          rebuild
    Nothing -> do
      hPutStrLn stderr "hie-fuzz: no ghc-environment file; running `cabal build` to materialise one..."
      rebuild
  where
    rebuild = do
      (ec, _out, err) <- readCreateProcessWithExitCode
        (proc "cabal"
          [ "build"
          , "--write-ghc-environment-files=always"
          ]) { cwd = Just dir } ""
      case ec of
        ExitSuccess -> newestEnvFile dir
        ExitFailure c -> do
          hPutStrLn stderr ("hie-fuzz: cabal build failed (exit " ++ show c ++ "): " ++ err)
          pure Nothing

-- | Parse the env file's `package-db <path>` lines and verify each path
-- resolves to an existing directory (relative paths against `dir`).
isEnvFileUsable :: FilePath -> FilePath -> IO Bool
isEnvFileUsable dir envP = do
  contents <- readFile envP
  let dbs = [ T.unpack (T.strip rest)
            | line <- map T.pack (lines contents)
            , Just rest <- [T.stripPrefix "package-db " line]
            ]
      resolve p
        | "/" `isPrefixOf` p = p
        | otherwise           = dir </> p
  oks <- mapM (\p -> doesDirectoryExist (resolve p)) dbs
  pure (and oks)

-- | Return the most recently modified `.ghc.environment.*` file in `dir`.
newestEnvFile :: FilePath -> IO (Maybe FilePath)
newestEnvFile dir = do
  entries <- listDirectory dir
  let candidates = [ dir </> e | e <- entries, ".ghc.environment." `isPrefixOf` takeFileName e
                                                || ".ghc.environment" `isSuffixOf` takeFileName e ]
  case candidates of
    []  -> pure Nothing
    [c] -> pure (Just c)
    cs  -> do
      timed <- mapM (\p -> (\t -> (t, p)) <$> getModificationTime p) cs
      pure (snd <$> find (const True) (sortBy (comparing (Down . fst)) timed))

dumpHoles :: Args -> IO ()
dumpHoles args = do
  let path = aSource args
      fn   = aFunction args
  -- Honour --cabal explicitly; try default first then auto-detect, just
  -- like the main run path. This keeps debug-mode behavior consistent
  -- with what users see in production.
  session <- resolveSession args
  r0 <- compileToHie session path
  r  <- case r0 of
    Left (GhcCompileFailed {}) | Nothing <- aCabalDir args -> do
      fallback <- resolveCabalFallback args
      case fallback of
        Just s -> compileToHie s path
        Nothing -> pure r0
    _ -> pure r0
  case r of
    Left e -> putStrLn (renderDriverError e)
    Right (hf, src) -> case findFunctionSpan fn hf of
      Nothing -> putStrLn ("function `" ++ fn ++ "` not found")
      Just sp -> do
        let importSet = unqualifiedImports src
            holes = findHoles src importSet Nothing sp hf
        putStrLn ("imports in scope: " ++ show (Set.toAscList importSet))
        putStrLn ""
        putStrLn ("function span: " ++ show (sp))
        putStrLn ""
        putStrLn ("holes (" ++ show (length holes) ++ "):")
        mapM_ printHole holes
        putStrLn ""
        putStrLn "--- raw AST dump (within span) ---"
        mapM_ (dumpAst sp 0) (Map.elems (getAsts (hie_asts hf)))

printHole :: Hole -> IO ()
printHole h =
  let ty   = T.unpack (holeType h)
      kind = case holeKind h of
        LitHole              -> "Lit"
        IdHole m occ         -> "Id  " ++ m ++ "." ++ occ
        LocalIdHole nm peers -> "Local " ++ nm ++ " peers=" ++ show peers
        ExprHole pat         -> "Expr " ++ show pat
  in putStrLn ("  " ++ kind ++ "  ::  " ++ ty)

dumpAst :: GHC.Types.SrcLoc.RealSrcSpan -> Int -> HieAST a -> IO ()
dumpAst fnSp depth (Node sni span_ kids)
  | not (containsSpan fnSp span_) =
      mapM_ (dumpAst fnSp depth) kids
  | otherwise = do
      let pad   = replicate (depth*2) ' '
          info  = Map.lookup SourceInfo (case sni of SourcedNodeInfo m -> m)
          ann   = case info of
            Nothing -> "<no source>"
            Just ni -> show (map (\(NodeAnnotation c t) -> unpackFS c ++ ":" ++ unpackFS t) (Set.toList (nodeAnnotations ni)))
          ids   = case info of
            Nothing -> []
            Just ni -> [ showIdent k | (k, _) <- Map.toList (nodeIdentifiers ni) ]
      putStrLn $ pad ++ "(" ++ shortSpan span_ ++ " " ++ ann
        ++ (if null ids then "" else " ids=" ++ show ids)
      mapM_ (dumpAst fnSp (depth+1)) kids

shortSpan :: GHC.Types.SrcLoc.RealSrcSpan -> String
shortSpan s =
  show (srcSpanStartLine s) ++ ":" ++ show (srcSpanStartCol s) ++ "-" ++
  show (srcSpanEndLine s) ++ ":" ++ show (srcSpanEndCol s)

showIdent :: Either a Name -> String
showIdent (Left _) = "<mod>"
showIdent (Right n) =
  case nameModule_maybe n of
    Just m  -> moduleNameString (moduleName m) ++ "." ++ occNameString (nameOccName n)
    Nothing -> "(local)" ++ occNameString (nameOccName n)
