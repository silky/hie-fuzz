{-# LANGUAGE CPP #-}
module HieFuzz.Iface
  ( lookupConstructors
  , lookupConstructorsHybrid
  , lookupSiblingConstructors
  ) where

import Control.Exception (try, SomeException)
import Control.Monad (when)
import Data.Char (isUpper, isSpace)
import Data.List (isPrefixOf, find)
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.IO (hPutStrLn, stderr)
import System.Process (readCreateProcessWithExitCode, proc)

import GHC.Driver.Env (HscEnv, hscEPS)
import GHC.Core.TyCon (TyCon, tyConDataCons_maybe, tyConName)
import GHC.Core.DataCon (dataConName, dataConTyCon, dataConSourceArity)
import GHC.Tc.Types (TcGblEnv (..))
import GHC.Types.TypeEnv (typeEnvElts)
import GHC.Types.TyThing (TyThing(..))
import GHC.Types.Name (nameOccName, nameModule_maybe)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Unit.External (eps_PTE)
import GHC.Unit.Module (moduleName, moduleNameString)
-- `nonDetNameEnvElts` is exported by `GHC.Types.Name.Env` across the
-- supported matrix (9.6 onwards). If we ever support GHC < 9.6, a CPP
-- shim around `nameEnvElts` will go here.
import GHC.Types.Name.Env (nonDetNameEnvElts)

-- | Look up the data constructors of `Mod.Type` by shelling out to
-- `ghc -e ":info Mod.Type"`. Returns the list of bare constructor names
-- on success, or `[]` on any failure (unknown name, parse failure, missing
-- ghc, …). Caller is expected to fall back to a static table.
--
-- We shell out rather than linking the `ghc` library directly: the existing
-- driver already invokes ghc as a subprocess, and a `ghc -e` round-trip is
-- fast enough for the few `Foo(..)` items in a typical import list. The
-- optional `extraArgs` carries `-package-env <file>` and any `--ghc-arg`
-- the user passed, so cabal-mode runs see the same package database.
--
-- Note on ambiguity: `ghc -e ":info Mod.Type"` will fail if the name isn't
-- in scope. That's the right behavior for our use case -- if the type isn't
-- visible to ghc, we shouldn't be making up constructor names for it.
lookupConstructors :: [String] -> String -> String -> IO [String]
lookupConstructors extraArgs modName typeName = do
  let qname = modName ++ "." ++ typeName
      args  = ["-w", "-Wno-unused-packages"] ++ extraArgs ++ ["-e", ":info " ++ qname]
  attempt <- try $ readCreateProcessWithExitCode (proc "ghc" args) ""
  case (attempt :: Either SomeException (ExitCode, String, String)) of
    Left _ -> pure []
    Right (ExitFailure _, _, _) -> pure []
    Right (ExitSuccess, out, _) -> pure (parseConstructors typeName out)

-- | Hybrid `(..)` constructor lookup: try the live `HscEnv` (when the
-- rich GHC-API compile succeeded), then fall back to shelling out to
-- `ghc -e ":info"`. On residual failure, emit a `[hie-fuzz]
-- DotDotResolutionFailed Mod.Type` line to stderr — but only when
-- `HIE_FUZZ_DEBUG=1` is set, so the default behaviour matches today's
-- quiet drop. Returns the union of any constructors either path
-- produced.
lookupConstructorsHybrid
  :: Maybe HscEnv -> [String] -> String -> String -> IO [String]
lookupConstructorsHybrid mHsc extraArgs modName tyName = do
  viaApi <- case mHsc of
    Nothing  -> pure []
    Just hsc -> lookupConstructorsViaHsc hsc modName tyName
  if not (null viaApi)
    then pure viaApi
    else do
      viaShell <- lookupConstructors extraArgs modName tyName
      when (null viaShell) (debugWarn modName tyName)
      pure viaShell

-- | Try to resolve `Mod.Type`'s constructors against the live `HscEnv`'s
-- already-loaded interfaces. Walks the home-package table and the
-- external package state for a `TyThing` whose name matches and which
-- is an algebraic data type.
--
-- This path catches the common case where the type's module was
-- imported (and so loaded into the EPS) by the rich compile. It does
-- not attempt to load fresh ifaces — that would require IfM-monad
-- plumbing for marginal benefit on top of the shell-out fallback.
-- | Walk the External Package State for a TyThing whose name matches
-- `Mod.Type` and which is an algebraic data type. Returns the
-- constructors' bare OccNames. The EPS is populated as a side effect
-- of the rich compile loading each import's iface, so this catches
-- exactly the imports the file actually used.
--
-- We deliberately do NOT walk arbitrary loaded modules to load fresh
-- ifaces — that would require IfM-monad plumbing for marginal benefit
-- on top of the shell-out fallback below.
lookupConstructorsViaHsc :: HscEnv -> String -> String -> IO [String]
lookupConstructorsViaHsc hsc modName tyName = do
  eps <- hscEPS hsc
  let allTyThings = nonDetNameEnvElts (eps_PTE eps)
      ctors = [ map (occNameString . nameOccName . dataConName) cs
              | ATyCon tc <- allTyThings
              , tyConMatches tc
              , Just cs <- [tyConDataCons_maybe tc]
              ]
  case ctors of
    (cs:_) -> pure cs
    []     -> pure []
  where
    tyConMatches :: TyCon -> Bool
    tyConMatches tc =
      let nm    = tyConName tc
          modOk = case nameModule_maybe nm of
            Just m  -> moduleNameString (moduleName m) == modName
            Nothing -> False
      in modOk && occNameString (nameOccName nm) == tyName

-- | Given a constructor name (e.g. `"Just"`) and its home module
-- (e.g. `"GHC.Internal.Maybe"`), look up the constructor in the live
-- `HscEnv` and return the *other* constructors of its parent data
-- type. Empty list if the name isn't a data constructor, the type
-- isn't algebraic, or the constructor is the type's only one.
--
-- Used by `pickId` as an additional candidate source for IdHoles
-- whose original is a data constructor — enabling mutations like
-- `Red → Blue` for `data Color = Red | Blue | Green` and
-- `Just x → Right x` for `Either`-style swaps where Hoogle can't see
-- the user's domain types.
lookupSiblingConstructors :: HscEnv -> Maybe TcGblEnv -> String -> String -> IO [String]
lookupSiblingConstructors hsc mTcg modName ctorName = do
  eps <- hscEPS hsc
  let epsThings = nonDetNameEnvElts (eps_PTE eps)
      homeThings = case mTcg of
        Just g  -> typeEnvElts (tcg_type_env g)
        Nothing -> []
      things = epsThings ++ homeThings
      -- Conservative: only emit siblings when both the original
      -- constructor and the candidate are nullary. This guarantees a
      -- type-safe swap (`Red <-> Blue` for `data Color = Red | Blue`)
      -- without engaging type-class machinery. Parameterised data
      -- constructors (`Just`, `Right`, `Node`) are out of scope here
      -- and continue to flow through the JustApp / NothingExpr
      -- ExprPattern path or Hoogle.
      siblings =
        [ map (nameOf . dataConName) otherCons
        | ATyCon tc <- things
        , Just cs <- [tyConDataCons_maybe tc]
        , match : _ <- [filter (isCtor . dataConName) cs]
        , dataConSourceArity match == 0
        , let parentTc = dataConTyCon match
        , Just parentCs <- [tyConDataCons_maybe parentTc]
        , let otherCons = filter sibling parentCs
        , not (null otherCons)
        ]
      sibling c =
        nameOf (dataConName c) /= ctorName
        && dataConSourceArity c == 0
  pure (concat (take 1 siblings))
  where
    nameOf = occNameString . nameOccName
    isCtor nm =
      nameOf nm == ctorName
      && case nameModule_maybe nm of
           Just m  -> moduleNameString (moduleName m) == modName
           Nothing -> False

debugWarn :: String -> String -> IO ()
debugWarn modName tyName = do
  dbg <- lookupEnv "HIE_FUZZ_DEBUG"
  case dbg of
    Just "1" -> hPutStrLn stderr
                  ("[hie-fuzz] DotDotResolutionFailed " <> modName <> "." <> tyName
                   <> " (Foo(..) silently dropped; try --cabal DIR)")
    _ -> pure ()

-- | Pick the `data Foo ... = C1 ... | C2 ... | ...` line out of `:info`'s
-- output and extract the constructor names.
--
-- GHC's `:info` output for a data type looks like:
--
--     type Maybe :: * -> *
--     data Maybe a = Nothing | Just a
--       -- Defined in `GHC.Internal.Maybe'
--     instance ...
--
-- We find the `data` (or `newtype`) line for our type, take the body to the
-- right of `=`, and split on `|`. Records and GADTs are handled by GHC's
-- single-line rendering -- when ghc breaks the declaration across lines we
-- give up rather than risk extracting something wrong.
parseConstructors :: String -> String -> [String]
parseConstructors typeName out =
  case find isOurDecl (joinContinuations (lines out)) of
    Nothing   -> []
    Just line -> extractFromDeclLine line
  where
    isOurDecl l =
      let stripped = dropWhile isSpace l
      in (("data "    `isPrefixOf` stripped) || ("newtype " `isPrefixOf` stripped))
         && declaresType (dropDataKw stripped)

    dropDataKw s
      | "data "    `isPrefixOf` s = dropWhile isSpace (drop 5 s)
      | "newtype " `isPrefixOf` s = dropWhile isSpace (drop 8 s)
      | otherwise                 = s

    -- After the keyword, the first "token" is the type name (possibly
    -- fully qualified). We split on space/`=`/EOL, dequalify the head
    -- token, and check that against the wanted type name.
    declaresType s =
      let (firstTok, _) = break (\c -> isSpace c || c == '=') s
      in dequalify firstTok == typeName

    extractFromDeclLine line = case dropWhile (/= '=') line of
      '=':rest -> filter (not . null) (map extractCtorName (splitOnBar rest))
      _        -> []

    -- Constructor separator is `|` at a top-level paren depth and surrounded
    -- by whitespace -- not the `|` inside an operator like `:|`.
    splitOnBar = goB (0 :: Int) []
      where
        goB _ acc []                        = [reverse acc]
        goB 0 acc (' ':'|':' ':rest)        = reverse acc : goB 0 [] rest
        goB 0 acc (' ':'|':'\t':rest)       = reverse acc : goB 0 [] rest
        goB d acc ('(':rest)                = goB (d + 1) ('(':acc) rest
        goB d acc (')':rest)                = goB (max 0 (d - 1)) (')':acc) rest
        goB d acc (c:rest)                  = goB d (c:acc) rest

    -- Each constructor description has one of:
    --   prefix form:  `Just a`, `Nothing`, `(:|) a [a]`
    --   infix form:   `!a :+ !a`, `Foo Int :<: Bar`
    -- We scan tokens; the first prefix-style constructor token (capitalised
    -- ident OR parenthesised operator) wins, otherwise the first `:`-prefixed
    -- operator token wins (infix form).
    extractCtorName s =
      let toks = map dequalify (tokenise (dropWhile isSpace s))
      in case find isPrefixCtor toks of
           Just t  -> stripParens t
           Nothing -> case find isInfixOp toks of
             Just t  -> t
             Nothing -> ""

    isPrefixCtor (c:_) | isUpper c  = True
    isPrefixCtor ('(':d:_)
      | d `elem` opChars            = True    -- `(:<|)`-style operator
      | otherwise                   = False
    isPrefixCtor _                  = False

    opChars :: [Char]
    opChars = "!#$%&*+./<=>?@\\^|-~:"

    -- Infix data ctors in Haskell start with `:`.
    isInfixOp (':':_) = True
    isInfixOp _       = False

    -- Take only the last segment of a `Qualified.Name`, since `:info` qualifies.
    dequalify n = case reverse (splitTop '.' n) of
      (last_:_) -> last_
      []        -> n

    stripParens ('(':rest) | not (null rest) && last rest == ')' = init rest
    stripParens s = s

    -- Token = run of non-space chars. Cheap; we ignore Haskell's lexical
    -- subtlety because :info's output is regular enough.
    tokenise [] = []
    tokenise s  =
      let (tok, rest) = break isSpace (dropWhile isSpace s)
      in if null tok then [] else tok : tokenise rest

-- | Join `:info` output's continuation lines into the parent line. GHC
-- breaks data declarations across lines when they're long:
--
--     data ViewL a
--       = EmptyL
--       | a :< Seq a
--       -- Defined in ...
--
-- A continuation is a line that starts with whitespace AND has more than
-- just whitespace + comment markers. We stop joining when we hit a line
-- starting at column 0 or a line that looks like the start of a new decl
-- (`instance`, `type`, etc.).
joinContinuations :: [String] -> [String]
joinContinuations [] = []
joinContinuations (l:ls) =
  let (cont, rest) = span isContinuation ls
  in unwords (l : cont) : joinContinuations rest
  where
    isContinuation s = case dropWhile (\c -> c == ' ' || c == '\t') s of
      ""                  -> False              -- blank line: not a continuation
      ('-':'-':_)         -> False              -- ghc's `-- Defined in ...` comment
      _ | leadsWithSpace s -> True
      _                   -> False
    leadsWithSpace (' ':_)  = True
    leadsWithSpace ('\t':_) = True
    leadsWithSpace _        = False

-- | `splitTop` reimplemented locally to avoid an extra import.
-- Split a string on a top-level character (not nested inside parens).
splitTop :: Char -> String -> [String]
splitTop = goS (0 :: Int) []
  where
    goS _ acc _   []             = [reverse acc]
    goS 0 acc sep (c:rest) | c == sep = reverse acc : goS 0 [] sep rest
    goS d acc sep (c:rest)
      | c == '('  = goS (d + 1) (c:acc) sep rest
      | c == ')'  = goS (max 0 (d - 1)) (c:acc) sep rest
      | otherwise = goS d (c:acc) sep rest
