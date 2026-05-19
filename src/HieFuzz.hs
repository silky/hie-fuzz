{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-deprecations #-}
module HieFuzz
  ( MutateError(..)
  , Mode(..)
  , Config(..)
  , defaultConfig
  , mutateFile
  -- * Shared-compile API (sweep / multi-attempt callers)
  --
  -- Compile a file once with `prepareForMutation`, then call
  -- `mutatePrepared` repeatedly with different gens / `cfgOnlyHole` values.
  -- Avoids paying the GHC + Hoogle-map cost per attempt.
  , Prepared
  , prepareForMutation
  , prepareForMutationWith
  , preparedFunctionNames
  , preparedHoleCount
  , preparedModuleName
  , mutatePrepared
  , ProjectCandidates
  , emptyProjectCandidates
  , buildProjectCandidates
  ) where

import Control.Exception (try, SomeException)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Text as T
import Data.Text (Text)
import Data.Char (isAlpha)
import Data.List (sortBy, isSuffixOf, isPrefixOf)
import Data.Ord (comparing)
import Data.Set (Set)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
-- `split` is deprecated in random >= 1.3 in favour of `splitGen`, but
-- `split` works in BOTH 1.2 (no splitGen yet) and 1.3 (still exported).
-- The deprecation warning is silenced module-wide below.
import System.Random (StdGen, randomR, split)

import GHC.Driver.Env.Types (HscEnv)
import GHC.Iface.Ext.Types (HieFile, hie_module)
import GHC.Tc.Types (TcGblEnv)
import GHC.Types.SrcLoc (RealSrcSpan)
import GHC.Unit.Module (moduleName, moduleNameString)

import HieFuzz.Driver
  ( compileToHie, compileToHieRich, CompiledModule(..)
  , DriverError, SessionConfig(..), defaultSessionConfig
  , loadHieFile )
import HieFuzz.Hoogle (queryAlternatives, HoogleResult(..), HoogleError)
import HieFuzz.Iface (lookupSiblingConstructors)
import HieFuzz.Imports
  ( unqualifiedImports, explicitImportMapIO, qualifiedImportAliases
  , ImportSpec(..), nameVisible )
import HieFuzz.Registry (Mode(..), lookupSpec', generateValue, defaultValueFor')
import HieFuzz.Splice (spanToByteRange, splice, ByteRange(..))
import HieFuzz.Walk
  (Hole(..), HoleKind(..), ExprPattern(..)
  , findFunctionSpan, findHoles, listFunctionNames, listFunctionTypes)

-- | Hard-coded supplements to Hoogle for narrow type queries where Hoogle's
-- own response is essentially just the original identifier itself.
--
-- Each entry must be visible from a bare-Prelude import in the version of
-- GHC the source compiles against -- without that, the mutated output
-- typechecks under our synthetic import set but fails under real GHC.
-- `pure` and `return` are in Prelude (post AMP). `empty` is NOT (it lives
-- in Control.Applicative); leaving it out for now means Nothing-position
-- holes are currently dead -- see T14_MaybeNothing for the documentation.
registryAlternatives :: Text -> [HoogleResult]
registryAlternatives t = case t of
  "a -> Maybe a" ->
    [ HoogleResult "pure"   "Control.Applicative" "pure :: Applicative f => a -> f a"
    , HoogleResult "return" "Control.Monad"       "return :: Monad m => a -> m a"
    ]
  -- Hoogle has `(:)` and `(++)` indexed, but its ranking rarely surfaces them
  -- for the common cons/append type queries -- the operators get drowned by
  -- the long tail of `a -> [a] -> [a]` results. We inject them directly so
  -- list-shaped holes get the operator swap reliably.
  "a -> [a] -> [a]" ->
    [ HoogleResult "(:)" "GHC.Internal.Base" "(:) :: a -> [a] -> [a]" ]
  "[a] -> [a] -> [a]" ->
    [ HoogleResult "(++)" "GHC.Internal.Base" "(++) :: [a] -> [a] -> [a]" ]

  -- Boolean operators. Hoogle returns these but its ranking buries them
  -- under unrelated `Bool -> Bool -> Bool` results.
  "Bool -> Bool -> Bool" ->
    [ HoogleResult "(&&)" "GHC.Classes" "(&&) :: Bool -> Bool -> Bool"
    , HoogleResult "(||)" "GHC.Classes" "(||) :: Bool -> Bool -> Bool"
    ]
  "Bool -> Bool" ->
    [ HoogleResult "not" "GHC.Classes" "not :: Bool -> Bool"
    , HoogleResult "id"  "GHC.Internal.Base" "id :: a -> a"
    ]

  -- Comparison. `Eq a => a -> a -> Bool` covers `==` and `/=`;
  -- `Ord a => a -> a -> Bool` covers `<`, `>`, `<=`, `>=`.
  "Eq a => a -> a -> Bool" ->
    [ HoogleResult "(==)" "GHC.Classes" "(==) :: Eq a => a -> a -> Bool"
    , HoogleResult "(/=)" "GHC.Classes" "(/=) :: Eq a => a -> a -> Bool"
    ]
  "Ord a => a -> a -> Bool" ->
    [ HoogleResult "(<)"  "GHC.Classes" "(<)  :: Ord a => a -> a -> Bool"
    , HoogleResult "(>)"  "GHC.Classes" "(>)  :: Ord a => a -> a -> Bool"
    , HoogleResult "(<=)" "GHC.Classes" "(<=) :: Ord a => a -> a -> Bool"
    , HoogleResult "(>=)" "GHC.Classes" "(>=) :: Ord a => a -> a -> Bool"
    ]
  "Ord a => a -> a -> a" ->
    [ HoogleResult "min" "GHC.Classes" "min :: Ord a => a -> a -> a"
    , HoogleResult "max" "GHC.Classes" "max :: Ord a => a -> a -> a"
    ]

  -- Tuple projections. Same shape, opposite element.
  "(a, b) -> a" ->
    [ HoogleResult "fst" "Data.Tuple" "fst :: (a, b) -> a" ]
  "(a, b) -> b" ->
    [ HoogleResult "snd" "Data.Tuple" "snd :: (a, b) -> b" ]

  -- Traversal-family swaps. The full Hoogle response is noisy.
  "Applicative f => (a -> f b) -> [a] -> f [b]" ->
    [ HoogleResult "traverse" "Data.Traversable" "traverse :: ..."
    , HoogleResult "mapM"     "Control.Monad"    "mapM :: ..."
    ]
  "Applicative f => (a -> f b) -> [a] -> f ()" ->
    [ HoogleResult "traverse_" "Data.Foldable" "traverse_ :: ..."
    , HoogleResult "mapM_"     "Control.Monad" "mapM_ :: ..."
    ]

  -- Tier 3: type-class instance method peer groups. Hoogle returns the
  -- right shapes but doesn't know which methods belong to the same class,
  -- so it ranks them weakly. Grouping them in the registry gives reliable
  -- intra-class swaps.

  -- Ord / Eq
  "Ord a => a -> a -> Ordering" ->
    [ HoogleResult "compare" "Data.Ord" "compare :: Ord a => a -> a -> Ordering" ]
  "Num a => a -> a" ->
    [ HoogleResult "negate" "GHC.Num" "negate :: Num a => a -> a"
    , HoogleResult "abs"    "GHC.Num" "abs    :: Num a => a -> a"
    , HoogleResult "signum" "GHC.Num" "signum :: Num a => a -> a"
    ]
  "Num a => a -> a -> a" ->
    [ HoogleResult "(+)" "GHC.Num" "(+) :: Num a => a -> a -> a"
    , HoogleResult "(-)" "GHC.Num" "(-) :: Num a => a -> a -> a"
    , HoogleResult "(*)" "GHC.Num" "(*) :: Num a => a -> a -> a"
    ]
  "Integral a => a -> a -> a" ->
    [ HoogleResult "div"  "GHC.Real" "div  :: Integral a => a -> a -> a"
    , HoogleResult "mod"  "GHC.Real" "mod  :: Integral a => a -> a -> a"
    , HoogleResult "quot" "GHC.Real" "quot :: Integral a => a -> a -> a"
    , HoogleResult "rem"  "GHC.Real" "rem  :: Integral a => a -> a -> a"
    ]
  "Show a => a -> String" ->
    [ HoogleResult "show" "Text.Show" "show :: Show a => a -> String" ]
  "Read a => String -> a" ->
    [ HoogleResult "read" "Text.Read" "read :: Read a => String -> a" ]
  "Enum a => a -> a" ->
    [ HoogleResult "succ" "GHC.Enum" "succ :: Enum a => a -> a"
    , HoogleResult "pred" "GHC.Enum" "pred :: Enum a => a -> a"
    ]
  "Bounded a => a" ->
    [ HoogleResult "minBound" "GHC.Enum" "minBound :: Bounded a => a"
    , HoogleResult "maxBound" "GHC.Enum" "maxBound :: Bounded a => a"
    ]

  -- Monadic Boolean guards. Same shape, opposite branch taken. The
  -- renderer now canonicalises GHC's internal `Unit` tycon to `()`, so
  -- the key uses user-spelling.
  "Applicative a => Bool -> a () -> a ()" ->
    [ HoogleResult "when"   "Control.Monad" "when   :: Applicative f => Bool -> f () -> f ()"
    , HoogleResult "unless" "Control.Monad" "unless :: Applicative f => Bool -> f () -> f ()"
    ]
  "Monad a => Bool -> a () -> a ()" ->
    [ HoogleResult "when"   "Control.Monad" "when   :: Monad m => Bool -> m () -> m ()"
    , HoogleResult "unless" "Control.Monad" "unless :: Monad m => Bool -> m () -> m ()"
    ]

  -- Foldable summary peers.
  "Foldable t => t a -> Int" ->
    [ HoogleResult "length" "Data.Foldable" "length :: Foldable t => t a -> Int" ]
  "(Foldable t, Num a) => t a -> a" ->
    [ HoogleResult "sum"     "Data.Foldable" "sum     :: ..."
    , HoogleResult "product" "Data.Foldable" "product :: ..."
    ]
  "(Foldable t, Ord a) => t a -> a" ->
    [ HoogleResult "minimum" "Data.Foldable" "minimum :: ..."
    , HoogleResult "maximum" "Data.Foldable" "maximum :: ..."
    ]

  -- Functor / Applicative / Monad
  "Functor f => (a -> b) -> f a -> f b" ->
    [ HoogleResult "fmap" "Data.Functor" "fmap :: Functor f => (a -> b) -> f a -> f b" ]
  "Functor f => a -> f b -> f a" ->
    [ HoogleResult "(<$)" "Data.Functor" "(<$) :: Functor f => a -> f b -> f a" ]

  -- List builders. Hoogle returns each individually; group for swap.
  "Int -> [a] -> [a]" ->
    [ HoogleResult "take" "GHC.List" "take :: Int -> [a] -> [a]"
    , HoogleResult "drop" "GHC.List" "drop :: Int -> [a] -> [a]"
    ]
  "Int -> a -> [a]" ->
    [ HoogleResult "replicate" "GHC.List" "replicate :: Int -> a -> [a]" ]
  "[a] -> Int" ->
    [ HoogleResult "length" "GHC.List" "length :: [a] -> Int" ]
  "[a] -> [a]" ->
    [ HoogleResult "reverse" "GHC.List" "reverse :: [a] -> [a]"
    , HoogleResult "init"    "GHC.List" "init    :: HasCallStack => [a] -> [a]"
    , HoogleResult "tail"    "GHC.List" "tail    :: HasCallStack => [a] -> [a]"
    , HoogleResult "cycle"   "GHC.List" "cycle   :: HasCallStack => [a] -> [a]"
    ]
  "[a] -> a" ->
    [ HoogleResult "head" "GHC.List" "head :: HasCallStack => [a] -> a"
    , HoogleResult "last" "GHC.List" "last :: HasCallStack => [a] -> a"
    ]

  _ -> []

data Config = Config
  { cfgFunction  :: !String
  , cfgMode      :: !Mode
  , cfgHoogleUrl :: !String
  , cfgOnlyHole  :: !(Maybe Int)
    -- ^ If set, mutateFile skips the shuffle and tries only the k-th hole
    -- (zero-based in the order findHoles returns them). Used by coverage
    -- testing to exercise each hole individually.
  , cfgSession   :: !SessionConfig
    -- ^ How to invoke GHC to produce the HIE file. `defaultSessionConfig`
    -- reproduces v1 behavior; cabal mode and the `--include-dir` /
    -- `--ghc-arg` flags populate this with extra knobs.
  , cfgAutoImport :: !Bool
    -- ^ When `True`, project-HIE candidates whose home module isn't
    -- already in scope can still be emitted: the splice writes
    -- `Mod.name` and an `import qualified Mod` line is added to the
    -- import block. When `False` (the default), such candidates are
    -- silently dropped — every emitted mutation stays a local edit.
    -- The auto-import path produces compile-safe mutations under our
    -- package + library-component filters, but does so by *changing
    -- the source's import block*, which is a bigger semantic edit
    -- than most mutation-testing workflows expect by default.
  } deriving Show

defaultConfig :: String -> Config
defaultConfig fn = Config fn Fresh "http://localhost:8080" Nothing defaultSessionConfig False

data MutateError
  = DriverFailed !DriverError
  | FunctionNotFound
  | NoApplicableMutation
  | HoogleFailed !HoogleError
  deriving Show

mutateFile
  :: Config
  -> StdGen
  -> FilePath
  -> IO (Either MutateError ByteString)
mutateFile cfg gen0 path = do
  r <- prepareForMutation (cfgSession cfg) path
  case r of
    Left e     -> pure (Left e)
    Right prep -> mutatePrepared cfg gen0 prep

-- | A file that has been compiled to HIE and had its import / Hoogle
-- visibility map resolved. Sweep / multi-attempt callers should construct
-- this once per file (via `prepareForMutation`) and then call
-- `mutatePrepared` many times to avoid paying compile + Hoogle-map cost
-- per attempt.
--
-- `_prepRich` is `Just` when the GHC-library compile succeeded. It carries
-- the live `HscEnv` + `TcGblEnv` used by:
--   * Phase-2 TcM-driven `Nothing`-type inference, and
--   * Phase-3 GHC-API `(..)` constructor lookup.
-- When the rich path fails, `Nothing` lets those features degrade to the
-- pre-existing HIE-only / shell-out behaviour so the shell harness keeps
-- working in environments where loading the GHC library at runtime is
-- impractical.
data Prepared = Prepared
  { _prepHieFile     :: !HieFile
  , _prepSrc         :: !ByteString
  , _prepRich        :: !(Maybe (HscEnv, TcGblEnv))
  , _prepHoogleMap   :: !(Map String ImportSpec)
  , _prepWalkerSet   :: !(Set String)
  , _prepQualAliases :: !(Map String String)
    -- ^ Module-name -> alias for every qualified import in the source
    -- (e.g. `Data.List -> "L"` for `import qualified Data.List as L`).
    -- Consulted by `pickId` so identifier-substitution holes emit
    -- correctly-qualified replacements.
  , _prepLocalsByType :: !(Map Text [HoogleResult])
    -- ^ Module-local same-type candidate index. Keys are rendered
    -- type-keys; values are HoogleResult-shaped candidates wrapping
    -- top-level FunBind names from this module. Built once in
    -- `prepareForMutation` and consulted as a third candidate source
    -- in `pickId` — fills the gap when Hoogle has no public hit and
    -- the static registry has no entry.
  , _prepProjectCands :: !ProjectCandidates
    -- ^ Project-wide same-type candidate index, built by walking
    -- `dist-newstyle/.../*.hie`. Same shape as `_prepLocalsByType`
    -- but covers every module in the project, not just the current
    -- one. When a candidate's home module isn't in the source's
    -- import set, `pickId` emits an auto-injected `import qualified`
    -- alongside the splice (see `Replacement`).
  , _prepImportInsertOffset :: !Int
    -- ^ Byte offset at which to insert an auto-generated `import`
    -- line. Sits just past the trailing newline of the last existing
    -- import (or just past `module ... where` if there are none).
    -- Used by `pickId`'s auto-import path.
  }

-- | A single mutation edit: the bytes to splice at the hole's range,
-- plus optionally an import line to inject elsewhere in the source.
-- The import path fires only when a project-HIE candidate's home
-- module isn't already in the user's import set.
data Replacement = Replacement
  { repHoleText  :: !ByteString
  , repAddImport :: !(Maybe ByteString)
  } deriving Show

simpleRepl :: ByteString -> Replacement
simpleRepl t = Replacement t Nothing

-- | Byte offset at which to insert a new `import` line. Walks the
-- source: any line whose stripped prefix is `import` extends the
-- "import block"; same goes for indented continuation lines (`  ( a`,
-- `  )`, etc.). The insert point is just past the last such line's
-- newline. If there are no imports, falls back to the line after the
-- module-header's `where`. If neither is found, returns 0 (top of
-- file).
findImportInsertOffset :: ByteString -> Int
findImportInsertOffset src =
  let chunks  = BSC.split '\n' src
      n       = length chunks
      offsets = scanl (\acc l -> acc + BS.length l + 1) 0 chunks
      strip   = BSC.dropWhile (\c -> c == ' ' || c == '\t')
      isImp l = "import " `BS.isPrefixOf` strip l || "import\t" `BS.isPrefixOf` strip l
      isCont l = case BSC.uncons l of
        Nothing     -> True
        Just (c, _) -> c == ' ' || c == '\t'
      walk i inImp lastEnd
        | i >= n = lastEnd
        | isImp (chunks !! i) = walk (i + 1) True (i + 1)
        | inImp && isCont (chunks !! i) = walk (i + 1) True (i + 1)
        | otherwise = walk (i + 1) False lastEnd
      lastImpEnd = walk 0 False 0
      -- Fallback: find the line after `module ... where`.
      moduleEndLine =
        let go i seenMod
              | i >= n = 0
              | otherwise =
                  let l = chunks !! i in
                  if "module " `BS.isPrefixOf` strip l
                    then if hasWhere l then i + 1 else go (i + 1) True
                    else if seenMod && hasWhere l then i + 1
                    else go (i + 1) seenMod
        in go 0 False
      hasWhere = BS.isInfixOf (BSC.pack "where")
      cutLine = if lastImpEnd == 0 then moduleEndLine else lastImpEnd
  in if cutLine >= length offsets
       then BS.length src
       else offsets !! cutLine

-- | Insert IMPORT at the source-wide offset POS. Doesn't validate; the
-- offset comes from `findImportInsertOffset`.
injectImportAt :: Int -> ByteString -> ByteString -> ByteString
injectImportAt pos imp src = BS.take pos src <> imp <> BS.drop pos src

-- | A type-key → [HoogleResult] map populated by reading every `.hie`
-- file under a project's `dist-newstyle`. Each candidate is a
-- top-level function defined anywhere in the project, indexed by its
-- rendered type. Acts as a fifth candidate source in `pickId`,
-- catching swaps that Hoogle (public packages only), the static
-- registry (~40 hard-coded shapes), and `_prepLocalsByType`
-- (current-module only) all miss.
newtype ProjectCandidates = ProjectCandidates
  { unProjectCandidates :: Map Text [HoogleResult] }

emptyProjectCandidates :: ProjectCandidates
emptyProjectCandidates = ProjectCandidates Map.empty

-- | Walk DIR for every `.hie` file, load each, extract top-level
-- function names + rendered types, and group by type-key. Files that
-- fail to load (version mismatch, corruption, etc.) are silently
-- skipped — partial data is better than no data.
--
-- The `keepPath` predicate filters HIE files BEFORE loading them; the
-- CLI uses this to drop files from packages that aren't in the
-- source's `build-depends` (which would produce
-- `Could not find module` GHC errors after auto-import).
buildProjectCandidates :: (FilePath -> Bool) -> FilePath -> IO ProjectCandidates
buildProjectCandidates keepPath root = do
  hieFiles <- walkHieFiles root
  entries  <- concat <$> mapM loadOne (filter keepPath hieFiles)
  pure (ProjectCandidates (foldr ins Map.empty entries))
  where
    loadOne path = do
      attempt <- try (loadHieFile path)
      case attempt :: Either SomeException HieFile of
        Left _    -> pure []
        Right hf  ->
          let modText = T.pack (moduleNameString (moduleName (hie_module hf)))
          in pure
               [ (ty, HoogleResult nmText modText (nmText <> " :: " <> ty))
               | (nm, ty) <- listFunctionTypes hf
               , let nmText = T.pack nm
               ]
    ins (ty, hr) = Map.insertWith (++) ty [hr]

-- | Recursively find every `*.hie` file under DIR. Skips dotted
-- directories. Returns an empty list if DIR doesn't exist.
walkHieFiles :: FilePath -> IO [FilePath]
walkHieFiles dir = do
  exists <- doesDirectoryExist dir
  if not exists then pure [] else do
    entries <- listDirectory dir
    results <- mapM handle entries
    pure (concat results)
  where
    handle e = do
      let full = dir </> e
      isDir <- doesDirectoryExist full
      if isDir
        then if "." `isPrefixOf` e then pure [] else walkHieFiles full
        else if ".hie" `isSuffixOf` e then pure [full] else pure []

-- | Compile a source file and resolve its import visibility once.
--
-- Tries the GHC-library compile (`compileToHieRich`) first so downstream
-- consumers see a live `HscEnv` + `TcGblEnv`. On any GHC-API failure we
-- fall back to the shell-out path (`compileToHie`); the new features
-- degrade silently rather than erroring out.
prepareForMutation :: SessionConfig -> FilePath -> IO (Either MutateError Prepared)
prepareForMutation = prepareForMutationWith emptyProjectCandidates

-- | `prepareForMutation` plus a pre-built project candidate index.
-- The sweep loop computes the index once at startup (via
-- `buildProjectCandidates`) and passes it to every file's prepare,
-- amortising the HIE-walk cost across the whole sweep.
prepareForMutationWith
  :: ProjectCandidates
  -> SessionConfig
  -> FilePath
  -> IO (Either MutateError Prepared)
prepareForMutationWith projCands session path = do
  rich <- compileToHieRich session path
  case rich of
    Right cm -> finish (cmHieFile cm) (cmSource cm)
                       (Just (cmHscEnv cm, cmTcGblEnv cm))
    Left _   -> do
      drv <- compileToHie session path
      case drv of
        Left e          -> pure (Left (DriverFailed e))
        Right (hf, src) -> finish hf src Nothing
  where
    finish hf src mRich = do
      let walkerSet  = unqualifiedImports src
          qualMap    = qualifiedImportAliases src
          envArgs    = case scPackageEnv session of
            Nothing -> []
            Just p  -> ["-package-env", p]
          ghcArgs    = envArgs ++ scExtraGhcArgs session
          modNameStr = moduleNameString (moduleName (hie_module hf))
          localsByType = buildLocalsByType modNameStr hf
      hoogleMap0 <- explicitImportMapIO (fst <$> mRich) ghcArgs src
      -- A module sees its own bindings unconditionally. Inject an
      -- `ImportAll` entry for the current module so `nameVisible`
      -- accepts same-module candidates (local FunBinds, ADT
      -- siblings) without needing the source to explicitly
      -- `import Self`.
      let hoogleMap = Map.insert modNameStr ImportAll hoogleMap0
          importOffset = findImportInsertOffset src
      pure (Right (Prepared hf src mRich hoogleMap walkerSet qualMap
                            localsByType projCands importOffset))

-- | Group top-level FunBind names by their rendered type-key, packaging
-- each entry as a `HoogleResult` so it flows through the existing
-- candidate pipeline (dedupByName, sameClass, section-`-` filters)
-- unchanged. Module name is used as the candidate's `hrModule` so
-- `nameVisible` reports it as in-scope (every name in the current
-- module is, by definition, visible to that module).
buildLocalsByType :: String -> HieFile -> Map Text [HoogleResult]
buildLocalsByType modNameStr hf =
  let modText = T.pack modNameStr
  in foldr (ins modText) Map.empty (listFunctionTypes hf)
  where
    ins modText (nm, ty) =
      let nmText    = T.pack nm
          candidate = HoogleResult nmText modText (nmText <> " :: " <> ty)
      in Map.insertWith (++) ty [candidate]

-- | Top-level function names of the prepared module, in declaration order.
preparedFunctionNames :: Prepared -> [String]
preparedFunctionNames (Prepared hf _ _ _ _ _ _ _ _) = listFunctionNames hf

-- | Dotted module name as declared by the source (e.g. `Hydra.Tx.Compat`).
-- Read straight from the HieFile so it matches what GHC's parser saw,
-- not a regex over the source bytes.
preparedModuleName :: Prepared -> String
preparedModuleName (Prepared hf _ _ _ _ _ _ _ _) =
  moduleNameString (moduleName (hie_module hf))

-- | Number of classified mutation holes inside function `fn`. `Nothing`
-- iff `fn` is not a top-level binding in the prepared module.
preparedHoleCount :: String -> Prepared -> Maybe Int
preparedHoleCount fn (Prepared hf src rich _ ws _ _ _ _) =
  case findFunctionSpan fn hf of
    Nothing -> Nothing
    Just sp -> Just (length (findHoles src ws (snd <$> rich) sp hf))

-- | Run one mutation attempt against an already-prepared module. Reuses
-- the compiled HIE and Hoogle-map; only the shuffle / candidate pick
-- depends on the gen.
mutatePrepared
  :: Config
  -> StdGen
  -> Prepared
  -> IO (Either MutateError ByteString)
mutatePrepared cfg gen0 (Prepared hf src rich hoogleMap walkerSet qualMap
                                  localsByType projCands impOffset) =
  case findFunctionSpan (cfgFunction cfg) hf of
    Nothing -> pure (Left FunctionNotFound)
    Just sp -> do
      let holes   = findHoles src walkerSet (snd <$> rich) sp hf
          ordered = case cfgOnlyHole cfg of
            Just k  -> take 1 (drop k holes)
            Nothing -> shuffle gen0 holes
      tryHoles cfg hoogleMap qualMap localsByType projCands rich impOffset src gen0 ordered

-- Try holes in randomized order; return the first successful mutation.
tryHoles
  :: Config
  -> Map String ImportSpec
  -> Map String String      -- module -> qualifier alias (qualified imports)
  -> Map Text [HoogleResult] -- module-local same-type candidates
  -> ProjectCandidates       -- project-wide same-type candidates
  -> Maybe (HscEnv, TcGblEnv) -- rich-compile context for ADT sibling lookup
  -> Int                    -- byte offset for auto-import injection
  -> ByteString
  -> StdGen
  -> [Hole]
  -> IO (Either MutateError ByteString)
tryHoles _cfg _is _qm _lt _pc _r _imp _src _gen [] = pure (Left NoApplicableMutation)
tryHoles cfg is qm lt pc r imp src gen (hole:rest) = do
  -- Split the gen so each hole's attempt sees a different draw. Without
  -- this, if `pickReplacement` for hole h0 returned Nothing and the same
  -- gen was passed to h1, both would see identical-shaped random sequences.
  let (gh, gr) = split gen
  res <- pickReplacement cfg is qm lt pc r src hole gh
  case res of
    Left e        -> pure (Left e)
    Right Nothing -> tryHoles cfg is qm lt pc r imp src gr rest
    Right (Just repl) ->
      let br      = spanToByteRange src (holeSpan hole)
          spliced = splice src br (repHoleText repl)
          -- Import insertion happens BEFORE the hole's byte position,
          -- so the post-splice source's import offset is unchanged
          -- from the original.
          final = case repAddImport repl of
            Nothing   -> spliced
            Just imp_ -> injectImportAt imp imp_ spliced
      in pure (Right final)

-- Fisher-Yates-ish shuffle (good enough; we only need one pick).
shuffle :: StdGen -> [a] -> [a]
shuffle _ [] = []
shuffle g xs =
  let (i, g') = randomR (0, length xs - 1) g
      (l, r)  = splitAt i xs
  in case r of
       []      -> l
       (h:t)   -> h : shuffle g' (l ++ t)

pickReplacement
  :: Config
  -> Map String ImportSpec
  -> Map String String        -- module-name -> qualifier alias (for qualified imports)
  -> Map Text [HoogleResult]  -- module-local same-type candidates
  -> ProjectCandidates        -- project-wide same-type candidates
  -> Maybe (HscEnv, TcGblEnv) -- rich-compile context for ADT sibling lookup
  -> ByteString
  -> Hole
  -> StdGen
  -> IO (Either MutateError (Maybe Replacement))
pickReplacement cfg is qm lt pc r src hole gen = case holeKind hole of
  LitHole               -> pure (fmap (fmap simpleRepl) (pickLit cfg src hole gen))
  IdHole modName occName -> pickId  cfg is qm lt pc r src hole modName occName gen
  LocalIdHole this peers -> pure (Right (Just (simpleRepl (pickLocal this peers gen))))
  ExprHole pat          -> pure (Right (Just (simpleRepl (exprRewrite src (holeSpan hole) pat))))

-- | Replacement text for an expression-level pattern. Some patterns return
-- a constant (`JustApp -> Nothing`); others splice sub-expressions from
-- the source bytes. The walker carries the relevant sub-spans in the
-- `ExprPattern` value so we don't need to re-walk the AST here.
exprRewrite :: ByteString -> RealSrcSpan -> ExprPattern -> ByteString
exprRewrite _   _    JustApp                    = "Nothing"
exprRewrite _   _    (NothingExpr inner)        =
  -- A concrete inner type was inferred from an ancestor's `Maybe T`
  -- AND the registry has a sample value for that type (the matcher
  -- guards on both). `defaultValueFor'` returns a static,
  -- runtime-valid sample. Parenthesise so the rewrite is safe in
  -- argument position (`Box Nothing` -> `Box (Just 0)`, not
  -- `Box Just 0`).
  --
  -- The defensive `Nothing` branch is unreachable in practice — the
  -- walker refuses to emit a NothingExpr hole when the registry has
  -- no sample, precisely so we never have to fall back to
  -- `undefined` at this layer.
  case defaultValueFor' inner of
    Just v  -> "(Just " <> v <> ")"
    Nothing -> "Nothing"
exprRewrite src _ (NotDrop argSp)               = sliceBytes src argSp
exprRewrite src _ (NegateDrop argSp)            = sliceBytes src argSp
exprRewrite src _ (ArithIdentity xSp)           = sliceBytes src xSp
exprRewrite src _ (TupleSwap aSp bSp)           =
  "(" <> sliceBytes src bSp <> ", " <> sliceBytes src aSp <> ")"
exprRewrite src outerSp (ListElementDrop dropSp) =
  -- The outer hole span covers the entire `[a, b, c]`. We re-emit the
  -- whole list, byte-deleting the dropSp region plus a following `,` and
  -- any adjacent whitespace so the result has no orphan separator.
  let outer = sliceBytes src outerSp
      outerStart = byteOffsetOf src outerSp
      dropStart  = byteOffsetOf src dropSp - outerStart
      dropEnd    = dropStart + sliceBytesLen src dropSp
      -- Eat one trailing comma + whitespace after the dropped region.
      afterDrop  = BS.drop dropEnd outer
      eaten      = eatCommaSpaces afterDrop
      before     = BS.take dropStart outer
      after      = BS.drop eaten afterDrop
  in before <> after
exprRewrite src outerSp (ArithSeqNudge upperSp delta) =
  -- Outer is the whole `[a..b]`. Re-emit the source bytes but with the
  -- upper-bound span replaced by `(upper + delta)`.
  let outer      = sliceBytes src outerSp
      outerStart = byteOffsetOf src outerSp
      upStart    = byteOffsetOf src upperSp - outerStart
      upEnd      = upStart + sliceBytesLen src upperSp
      upperBytes = BS.take (upEnd - upStart) (BS.drop upStart outer)
      before     = BS.take upStart outer
      after      = BS.drop upEnd outer
      nudged     = "(" <> upperBytes <> " + " <> BSC.pack (show delta) <> ")"
  in before <> nudged <> after
exprRewrite _   _ LambdaToId                     = "id"
exprRewrite _   _ PatWildcard                    = "_"
exprRewrite src _ (FromIntegralDrop argSp)       = sliceBytes src argSp
exprRewrite src _ (SeqDrop bSp)                  = sliceBytes src bSp
exprRewrite src _ (BangDrop innerSp)             = sliceBytes src innerSp
exprRewrite src _ (AndThenDrop rhsSp) =
  sliceBytes src rhsSp
exprRewrite _   _ ActionDrop          = "pure ()"
exprRewrite src outerSp (DoStmtDrop _doSp stmtSp) =
  -- Slice the whole do-block; byte-delete the dropped statement's
  -- region and any trailing newline / indentation so the result has
  -- no orphan blank line.
  let outer      = sliceBytes src outerSp
      outerStart = byteOffsetOf src outerSp
      stStart    = byteOffsetOf src stmtSp - outerStart
      stEnd      = stStart + sliceBytesLen src stmtSp
      afterDrop  = BS.drop stEnd outer
      eaten      = eatNewlineAndSpaces afterDrop
      before     = BS.take stStart outer
      after      = BS.drop eaten afterDrop
  in before <> after
exprRewrite src outerSp (RecordFieldSwap aSp bSp) =
  -- Two value-spans inside a RecordUpd / RecordCon, swap them in place.
  let outer      = sliceBytes src outerSp
      outerStart = byteOffsetOf src outerSp
      aStart     = byteOffsetOf src aSp - outerStart
      aEnd       = aStart + sliceBytesLen src aSp
      bStart     = byteOffsetOf src bSp - outerStart
      bEnd       = bStart + sliceBytesLen src bSp
      aBytes     = BS.take (aEnd - aStart) (BS.drop aStart outer)
      bBytes     = BS.take (bEnd - bStart) (BS.drop bStart outer)
      before     = BS.take aStart outer
      between    = BS.take (bStart - aEnd) (BS.drop aEnd outer)
      after      = BS.drop bEnd outer
  in before <> bBytes <> between <> aBytes <> after
exprRewrite src outerSp (CaseArmSwap aSp bSp) =
  -- Re-emit the case expression's source with two arm regions swapped.
  let outer      = sliceBytes src outerSp
      outerStart = byteOffsetOf src outerSp
      aStart     = byteOffsetOf src aSp - outerStart
      aEnd       = aStart + sliceBytesLen src aSp
      bStart     = byteOffsetOf src bSp - outerStart
      bEnd       = bStart + sliceBytesLen src bSp
      aBytes     = BS.take (aEnd - aStart) (BS.drop aStart outer)
      bBytes     = BS.take (bEnd - bStart) (BS.drop bStart outer)
      before     = BS.take aStart outer
      between    = BS.take (bStart - aEnd) (BS.drop aEnd outer)
      after      = BS.drop bEnd outer
  in before <> bBytes <> between <> aBytes <> after
exprRewrite src _ (LambdaEtaReduce funSp) = sliceBytes src funSp
exprRewrite src _ (LetInline rhsSp useSps bodySp) =
  -- Emit `body` with every use-site of the bound name replaced by `(rhs)`.
  -- Substitutions are applied in reverse source order so earlier offsets
  -- aren't disturbed by edits at later ones.
  let body      = sliceBytes src bodySp
      bodyStart = byteOffsetOf src bodySp
      rhs       = sliceBytes src rhsSp
      sorted    = reverse (sortByPos useSps)
  in foldl (\acc uSp ->
              let s     = byteOffsetOf src uSp - bodyStart
                  e     = s + sliceBytesLen src uSp
              in BS.take s acc <> "(" <> rhs <> ")" <> BS.drop e acc)
           body
           sorted
  where
    sortByPos = sortBy (comparing (byteOffsetOf src))
exprRewrite src _ (CaseKnownConCollapse bindings bodySp) =
  -- Emit `let v1 = a1; v2 = a2 in body`; empty bindings list means just body.
  let body = sliceBytes src bodySp
      bindBytes = BS.intercalate "; "
                    [ sliceBytes src varSp <> " = " <> sliceBytes src argSp
                    | (argSp, varSp) <- bindings
                    ]
  in if null bindings
       then body
       else "let " <> bindBytes <> " in " <> body

-- | SVR pick: choose one of the in-scope same-type peers and splice its name.
-- Caller's gen has already been split out so picks are reproducible per-hole.
pickLocal :: String -> [String] -> StdGen -> ByteString
pickLocal _ [] _   = ""    -- shouldn't happen; classifyLocalUse filters [].
pickLocal _ ps gen =
  let n      = length ps
      (i, _) = randomR (0, n - 1) gen
  in BSC.pack (ps !! i)

byteOffsetOf :: ByteString -> RealSrcSpan -> Int
byteOffsetOf src sp = case spanToByteRange src sp of
  ByteRange s _ -> s

sliceBytesLen :: ByteString -> RealSrcSpan -> Int
sliceBytesLen src sp = case spanToByteRange src sp of
  ByteRange s e -> e - s

-- | Skip past one newline + the following indentation. Used by
-- `DoStmtDrop`: after byte-deleting a statement, eat the trailing
-- newline so the next statement isn't preceded by a blank line.
eatNewlineAndSpaces :: ByteString -> Int
eatNewlineAndSpaces b = case BSC.uncons b of
  Just ('\n', rest) -> 1 + BS.length (BSC.takeWhile (== ' ') rest)
  _                 -> 0

eatCommaSpaces :: ByteString -> Int
eatCommaSpaces b = case BSC.uncons (BSC.dropWhile isWs b) of
  Just (',', rest) -> BS.length b - BS.length rest + countWs rest
  _                -> 0
  where
    isWs c = c == ' ' || c == '\t' || c == '\n'
    countWs = BS.length . BSC.takeWhile isWs

pickLit
  :: Config
  -> ByteString
  -> Hole
  -> StdGen
  -> Either MutateError (Maybe ByteString)
pickLit cfg src hole gen
  -- The `Text` and `ByteString` literal specs splice a bare `"..."`
  -- string that only typechecks under `OverloadedStrings`. Refuse
  -- those mutations when the extension isn't enabled in the source.
  | needsOverloadedStrings (holeType hole)
  , not (sourceHasOverloadedStrings src)
  = Right Nothing
  | otherwise
  = case lookupSpec' (holeType hole) of
      Nothing   -> Right Nothing
      Just spec ->
        let original = sliceBytes src (holeSpan hole)
            repl     = generateValue spec (cfgMode cfg) original gen
        in Right (Just (parenIfNeg repl))

-- | Holes whose splice depends on `OverloadedStrings` being enabled.
needsOverloadedStrings :: Text -> Bool
needsOverloadedStrings ty = ty `elem` ["Text", "ByteString"]

-- | Does the source enable `OverloadedStrings`? We accept either a
-- per-file `{-# LANGUAGE OverloadedStrings #-}` pragma or a cabal-style
-- `default-extensions: OverloadedStrings` (the latter shouldn't appear
-- in source, but matches the literal pragma form too). Heuristic
-- byte-scan; cheap.
sourceHasOverloadedStrings :: ByteString -> Bool
sourceHasOverloadedStrings src = BSC.pack "OverloadedStrings" `BS.isInfixOf` src

pickId
  :: Config
  -> Map String ImportSpec
  -> Map String String      -- module -> qualifier (qualified imports)
  -> Map Text [HoogleResult] -- module-local same-type candidates
  -> ProjectCandidates       -- project-wide same-type candidates
  -> Maybe (HscEnv, TcGblEnv) -- rich-compile context for ADT sibling lookup
  -> ByteString
  -> Hole
  -> String                 -- home module of the original identifier
  -> String                 -- original OccName
  -> StdGen
  -> IO (Either MutateError (Maybe Replacement))
pickId cfg is qm lt projCands richEnv src hole holeModule occName gen = do
  let ty = holeType hole
  -- ADT sibling lookup. Returns a (possibly empty) list of nullary
  -- sibling constructor names for the original identifier. Consulted
  -- via the rich compile's HscEnv (external types) + TcGblEnv
  -- (home-module types). Same-module siblings are kept unqualified;
  -- imported same-module-as-hole siblings flow through the qualifier
  -- rewrite in qualifyReplacement.
  rAdt <- case richEnv of
    Nothing -> pure []
    Just (h, g) -> do
      sibs <- lookupSiblingConstructors h (Just g) holeModule occName
      pure [ HoogleResult (T.pack s) (T.pack holeModule) (T.pack (s <> " :: " <> T.unpack ty))
           | s <- sibs ]
  -- Only the exact-type Hoogle query is consulted. The previous
  -- constraint-stripped query (`rStripped`) returned candidates whose
  -- constraint set could differ from the hole's -- e.g., filling a
  -- `[a] -> [a]` hole with `sort :: Ord a => [a] -> [a]`, which fails
  -- to typecheck at an unconstrained `a`. Dropping it removes the only
  -- Hoogle path that could produce a non-typechecking mutation.
  rExact <- queryAlternatives (cfgHoogleUrl cfg) is qm occName (":: " <> ty)
  -- A Hoogle outage or empty result must NOT abort the registry path:
  -- many of our most useful peers (when/unless, min/max, sequence_/
  -- traverse_, etc.) live in the registry, and exotic-type holes
  -- (rendered with `Unit`, `Tuple2`, etc.) won't match anything
  -- public-Hoogle returns.
  let exact = case rExact of
        Left _   -> []
        Right xs -> xs
  let original  = sliceBytes src (holeSpan hole)
      -- Registry results bypass the per-call `nameVisible` filter that
      -- Hoogle results go through. Apply it here so we don't suggest
      -- e.g. `init` from `GHC.List` when only `Data.List (sort, reverse)`
      -- is imported under `NoImplicitPrelude`.
      rReg      = filter
                    (\r -> nameVisible is (T.unpack (hrModule r)) (T.unpack (hrName r))
                        || candidateIsQualified qm r)
                    (registryAlternatives ty)
      -- Hoogle's results were already nameVisible-filtered upstream; widen
      -- here so candidates from qualified-only modules survive (they're
      -- safe to splice as `Q.<name>` below).
      exact'    = filter (\r -> nameVisible is (T.unpack (hrModule r)) (T.unpack (hrName r))
                             || candidateIsQualified qm r)
                         exact
      -- Third source: same-type top-level bindings from the current
      -- module. The module name on each candidate is the current
      -- module, so `nameVisible` always returns True (a module sees
      -- its own bindings) and the candidate survives the filter
      -- without needing any explicit import. Also exclude the
      -- original itself to avoid the no-op swap.
      rLocal    = filter ((/= T.pack occName) . hrName)
                         (Map.findWithDefault [] ty lt)
      -- Fourth source: nullary ADT siblings of the original identifier
      -- (`data Color = Red | Blue | Green` swaps). The lookup is
      -- arity-filtered at the Iface.hs layer so we can't suggest a
      -- type-incompatible swap. Only fires when the rich compile gave
      -- us an HscEnv.
      rAdtFiltered = filter (\r -> nameVisible is (T.unpack (hrModule r)) (T.unpack (hrName r))
                                || candidateIsQualified qm r)
                            rAdt
      -- Fifth source: same-type candidates discovered by walking
      -- every `.hie` in the project's `dist-newstyle`. Two modes,
      -- selected by `cfgAutoImport`:
      --
      --   * `cfgAutoImport = False` (default): drop any candidate
      --     whose home module isn't already reachable. Mutations
      --     stay strictly local — no new `import` lines injected.
      --
      --   * `cfgAutoImport = True`: keep cross-module candidates;
      --     the splice path below qualifies them as `Mod.name` and
      --     adds an `import qualified Mod` line to the source's
      --     import block.
      --
      -- Operator-style candidates that aren't already in scope are
      -- rejected unconditionally: splicing `Mod.(<+>)` is a parse
      -- error and we'd need to track operator-vs-backticked use-site
      -- formatting to emit the correct `(Mod.<+>)` / `` `Mod.<+>` ``
      -- form.
      rProject  = filter (\r ->
                    let modS  = T.unpack (hrModule r)
                        nameS = T.unpack (hrName r)
                        inScope = nameVisible is modS nameS || candidateIsQualified qm r
                    in hrName r /= T.pack occName
                       && not (isOperatorStyle nameS && not inScope)
                       && (cfgAutoImport cfg || inScope))
                         (Map.findWithDefault [] ty (unProjectCandidates projCands))
      merged    = dedupByName (exact' ++ rReg ++ rLocal ++ rAdtFiltered ++ rProject)
      compat    = filter (sameClass original . T.unpack . hrName) merged
      -- Sections (`(+ 7)`, `(< 100)`) live syntactically inside `(...)`
      -- but `(- 7)` is NOT a section -- Haskell parses it as `negate 7`.
      -- So if the hole is in section position, we must not offer `-`
      -- as a swap. The walker's AST-based check sets `holeInSection`
      -- when it sees a `SectionL`/`SectionR` ancestor, but GHC 9.10's
      -- HIE frequently normalises `(* 2)` to `HsPar (HsApp op arg)`
      -- with no section annotation -- the bytewise fallback catches
      -- that shape.
      inSecByte = let br = spanToByteRange src (holeSpan hole)
                      prevC = if rStart br > 0
                                then Just (BSC.index src (rStart br - 1))
                                else Nothing
                  in prevC == Just '('
      safe      = if holeInSection hole || inSecByte
                    then filter ((/= "-") . T.unpack . hrName) compat
                    else compat
      useSiteQualifier = lookupAnyQualifier qm holeModule original
  case safe of
    [] -> pure (Right Nothing)
    _  -> do
      let n      = length safe
          (i, _) = randomR (0, n - 1) gen
          pick   = safe !! i
          pickedMod  = T.unpack (hrModule pick)
          pickedName = T.unpack (hrName pick)
          rendered   = renderId original pickedName
          -- If the candidate's home module is already reachable (in
          -- `is` or `qm`), `qualifyReplacement` handles the splice
          -- as-is. If it's not — the auto-import path — we splice
          -- as `Mod.name` and emit an `import qualified Mod` line
          -- alongside.
          alreadyInScope =
            nameVisible is pickedMod pickedName || pickedMod `Map.member` qm
      pure $ Right $ Just $
        if alreadyInScope
          then simpleRepl (BSC.pack (qualifyReplacement qm pickedMod useSiteQualifier rendered))
          else
            let qualText = pickedMod <> "." <> rendered
                impLine  = BSC.pack ("import qualified " <> pickedMod <> "\n")
            in Replacement (BSC.pack qualText) (Just impLine)

-- | If the use site reaches the hole's home module through a qualifier
-- (or the original source text starts with `Q.`), return that qualifier;
-- otherwise `Nothing`. We check the source text directly so that
-- qualifier-stripping survives module-aliasing quirks the HIE may not
-- have recorded.
lookupAnyQualifier
  :: Map String String   -- module -> alias
  -> String              -- the hole's home module
  -> ByteString          -- the original source bytes of the hole span
  -> Maybe String
lookupAnyQualifier qm holeModule original =
  case Map.lookup holeModule qm of
    Just a  -> Just a
    Nothing ->
      let txt = BSC.unpack original
      in case break (== '.') txt of
           (q, '.':_) | q `elem` Map.elems qm -> Just q
           _                                  -> Nothing

-- | True iff a Hoogle candidate's home module is reachable via *some*
-- qualified import. Used to widen the nameVisible filter so candidates
-- from qualified-only modules are kept (the splicer will re-qualify them
-- on output).
candidateIsQualified :: Map String String -> HoogleResult -> Bool
candidateIsQualified qm r = T.unpack (hrModule r) `Map.member` qm

-- | Produce the final replacement text for an identifier hole, with
-- qualification applied per the cross-module auto-qualification rule:
--
--   * If the candidate's home module is qualified-imported as `Q`, emit
--     `Q.<name>`. This is required when the candidate is otherwise
--     not in scope (the only way to reach it).
--   * Otherwise, if the candidate is unqualified-visible, emit the bare
--     `<name>`. (Even if the use site was qualified — the bare name is
--     unambiguous when in scope.)
--   * If the use site was qualified but the candidate is bare-visible,
--     we still prefer the bare emit so the splice is the minimal change.
qualifyReplacement
  :: Map String String   -- module -> alias for qualified imports
  -> String              -- candidate's home module
  -> Maybe String        -- use-site qualifier (if any)
  -> String              -- already-rendered bare replacement
  -> String
qualifyReplacement qm candidateMod useQual base =
  case Map.lookup candidateMod qm of
    Just q  -> q <> "." <> stripExistingQual base
    Nothing -> case useQual of
      Just _  -> stripExistingQual base
      Nothing -> base
  where
    -- If `base` already starts with `Q.` for some Q in qm's values, strip it
    -- so we don't double-qualify (`L.L.sort`). Renderers occasionally emit
    -- pre-qualified names; this defends against that.
    stripExistingQual s = case break (== '.') s of
      (q, '.':rest) | q `elem` Map.elems qm -> rest
      _                                     -> s

dedupByName :: [HoogleResult] -> [HoogleResult]
dedupByName = go mempty
  where
    go _    []     = []
    go seen (r:rs)
      | hrName r `elem` seen = go seen rs
      | otherwise            = r : go (hrName r : seen) rs

-- ---------------------------------------------------------------------------
-- helpers

sliceBytes :: ByteString -> RealSrcSpan -> ByteString
sliceBytes src sp =
  let br = spanToByteRange src sp
  in BS.take (rEnd br - rStart br) (BS.drop (rStart br) src)

-- An identifier is "operator-style" if it starts with a non-letter symbol.
isOperatorStyle :: String -> Bool
isOperatorStyle [] = False
isOperatorStyle ('(':rest) = isOperatorStyle (takeWhile (/= ')') rest)
isOperatorStyle (c:_) = not (isAlpha c) && c /= '_' && c /= '\''

sameClass :: ByteString -> String -> Bool
sameClass orig new =
  isOperatorStyle (BSC.unpack orig) == isOperatorStyle new

-- Render the chosen identifier in the same syntactic flavour as the original.
-- GHC's HIE files give parenthesized operators (e.g. `(+)`) a single HsVar
-- whose source span covers the parens, so the original we slice is `(+)` —
-- not `+`. If we don't re-wrap the replacement, `foldr (+) 0 xs` mutates to
-- `foldr - 0 xs`, which is a parse error. The same applies to backticked
-- names like `` `mod` ``.
renderId :: ByteString -> String -> String
renderId original new = case BSC.unpack original of
  '(':rest | endsWith ')' rest -> "(" <> bare <> ")"
  '`':rest | endsWith '`' rest -> "`" <> bare <> "`"
  _                            -> bare
  where
    bare = stripWrap new
    endsWith c xs = not (null xs) && last xs == c
    stripWrap s = case s of
      '(':r | endsWith ')' r -> init r
      '`':r | endsWith '`' r -> init r
      _                      -> s

-- A negative integer like "-3" can be unsafe to splice into application
-- positions (`f -3` parses as subtraction). Wrap in parens defensively.
parenIfNeg :: ByteString -> ByteString
parenIfNeg b = case BSC.unpack b of
  ('-':_) -> "(" <> b <> ")"
  _       -> b
