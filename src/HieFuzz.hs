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
  , preparedFunctionNames
  , preparedHoleCount
  , preparedModuleName
  , mutatePrepared
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Text as T
import Data.Text (Text)
import Data.Char (isAlpha)
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Set (Set)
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
  , DriverError, SessionConfig(..), defaultSessionConfig )
import HieFuzz.Hoogle (queryAlternatives, HoogleResult(..), HoogleError)
import HieFuzz.Imports
  ( unqualifiedImports, explicitImportMapIO, qualifiedImportAliases
  , ImportSpec, nameVisible )
import HieFuzz.Registry (Mode(..), lookupSpec, generateValue, defaultValueFor)
import HieFuzz.Splice (spanToByteRange, splice, ByteRange(..))
import HieFuzz.Walk
  (Hole(..), HoleKind(..), ExprPattern(..)
  , findFunctionSpan, findHoles, listFunctionNames)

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

  -- Monadic Boolean guards. Same shape, opposite branch taken. The HIE
  -- renderer prints `f ()` as `a Unit` after tidying, so we register
  -- both spellings.
  "Applicative a => Bool -> a Unit -> a Unit" ->
    [ HoogleResult "when"   "Control.Monad" "when   :: Applicative f => Bool -> f () -> f ()"
    , HoogleResult "unless" "Control.Monad" "unless :: Applicative f => Bool -> f () -> f ()"
    ]
  "Monad a => Bool -> a Unit -> a Unit" ->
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
  } deriving Show

defaultConfig :: String -> Config
defaultConfig fn = Config fn Fresh "http://localhost:8080" Nothing defaultSessionConfig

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
  }

-- | Compile a source file and resolve its import visibility once.
--
-- Tries the GHC-library compile (`compileToHieRich`) first so downstream
-- consumers see a live `HscEnv` + `TcGblEnv`. On any GHC-API failure we
-- fall back to the shell-out path (`compileToHie`); the new features
-- degrade silently rather than erroring out.
prepareForMutation :: SessionConfig -> FilePath -> IO (Either MutateError Prepared)
prepareForMutation session path = do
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
      hoogleMap <- explicitImportMapIO (fst <$> mRich) ghcArgs src
      pure (Right (Prepared hf src mRich hoogleMap walkerSet qualMap))

-- | Top-level function names of the prepared module, in declaration order.
preparedFunctionNames :: Prepared -> [String]
preparedFunctionNames (Prepared hf _ _ _ _ _) = listFunctionNames hf

-- | Dotted module name as declared by the source (e.g. `Hydra.Tx.Compat`).
-- Read straight from the HieFile so it matches what GHC's parser saw,
-- not a regex over the source bytes.
preparedModuleName :: Prepared -> String
preparedModuleName (Prepared hf _ _ _ _ _) =
  moduleNameString (moduleName (hie_module hf))

-- | Number of classified mutation holes inside function `fn`. `Nothing`
-- iff `fn` is not a top-level binding in the prepared module.
preparedHoleCount :: String -> Prepared -> Maybe Int
preparedHoleCount fn (Prepared hf src rich _ ws _) =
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
mutatePrepared cfg gen0 (Prepared hf src rich hoogleMap walkerSet qualMap) =
  case findFunctionSpan (cfgFunction cfg) hf of
    Nothing -> pure (Left FunctionNotFound)
    Just sp -> do
      let holes   = findHoles src walkerSet (snd <$> rich) sp hf
          ordered = case cfgOnlyHole cfg of
            Just k  -> take 1 (drop k holes)
            Nothing -> shuffle gen0 holes
      tryHoles cfg hoogleMap qualMap src gen0 ordered

-- Try holes in randomized order; return the first successful mutation.
tryHoles
  :: Config
  -> Map String ImportSpec
  -> Map String String      -- module -> qualifier alias (qualified imports)
  -> ByteString
  -> StdGen
  -> [Hole]
  -> IO (Either MutateError ByteString)
tryHoles _cfg _is _qm _src _gen [] = pure (Left NoApplicableMutation)
tryHoles cfg is qm src gen (hole:rest) = do
  -- Split the gen so each hole's attempt sees a different draw. Without
  -- this, if `pickReplacement` for hole h0 returned Nothing and the same
  -- gen was passed to h1, both would see identical-shaped random sequences.
  let (gh, gr) = split gen
  res <- pickReplacement cfg is qm src hole gh
  case res of
    Left e         -> pure (Left e)
    Right Nothing  -> tryHoles cfg is qm src gr rest
    Right (Just r) ->
      let br = spanToByteRange src (holeSpan hole)
      in pure (Right (splice src br r))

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
  -> ByteString
  -> Hole
  -> StdGen
  -> IO (Either MutateError (Maybe ByteString))
pickReplacement cfg is qm src hole gen = case holeKind hole of
  LitHole               -> pure (pickLit cfg src hole gen)
  IdHole modName occName -> pickId  cfg is qm src hole modName occName gen
  LocalIdHole this peers -> pure (Right (Just (pickLocal this peers gen)))
  ExprHole pat          -> pure (Right (Just (exprRewrite src (holeSpan hole) pat)))

-- | Replacement text for an expression-level pattern. Some patterns return
-- a constant (`JustApp -> Nothing`); others splice sub-expressions from the
-- source bytes (`IfFlip`). The walker carries the relevant
-- sub-spans in the `ExprPattern` value so we don't need to re-walk the AST
-- here.
exprRewrite :: ByteString -> RealSrcSpan -> ExprPattern -> ByteString
exprRewrite _   _    JustApp                    = "Nothing"
exprRewrite _   _    (NothingExpr inner)        =
  -- A concrete inner type was inferred from an ancestor's `Maybe T`.
  -- `defaultValueFor` returns a static, runtime-valid sample. We
  -- always parenthesise so the rewrite is safe in argument position
  -- (e.g. `Box Nothing` -> `Box (Just 0)`, not `Box Just 0`). The
  -- matcher (`matchNothingExpr` in Walk.hs) refuses to emit this
  -- hole when no sample is available, so the `Nothing -> ""` branch
  -- below is a defensive guard that should never fire in practice.
  case defaultValueFor inner of
    Just v  -> "(Just " <> v <> ")"
    Nothing -> "Nothing"  -- no-op rewrite; effectively skipped
exprRewrite src _ (IfFlip cSp tSp eSp)          =
  -- `if c then a else b` -> `if not (c) then b else a`. We parenthesise the
  -- negated condition defensively; without that, `if x == 0` mutates to
  -- `if not x == 0` which parses as `(not x) == 0`.
  "if not (" <> sliceBytes src cSp <> ") then "
  <> sliceBytes src eSp
  <> " else " <> sliceBytes src tSp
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
pickLit cfg src hole gen = case lookupSpec (holeType hole) of
  Nothing   -> Right Nothing
  Just spec ->
    let original = sliceBytes src (holeSpan hole)
        repl     = generateValue spec (cfgMode cfg) original gen
    in Right (Just (parenIfNeg repl))

pickId
  :: Config
  -> Map String ImportSpec
  -> Map String String      -- module -> qualifier (qualified imports)
  -> ByteString
  -> Hole
  -> String                 -- home module of the original identifier
  -> String                 -- original OccName
  -> StdGen
  -> IO (Either MutateError (Maybe ByteString))
pickId cfg is qm src hole holeModule occName gen = do
  let ty = holeType hole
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
      merged    = dedupByName (exact' ++ rReg)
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
          qualified  = qualifyReplacement qm pickedMod useSiteQualifier rendered
      pure (Right (Just (BSC.pack qualified)))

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
