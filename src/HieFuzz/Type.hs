{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
module HieFuzz.Type
  ( TypeKey
  , renderTypeKey
  , renderHoogleQuery
  , renderTypeFromIndex
  ) where

import Data.Array (Array)
import Data.Char (isDigit)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Text as T
import Data.Text (Text)
import GHC.Iface.Ext.Types
  ( HieType(..), HieTypeFix(..), HieTypeFlat, HieArgs(..), TypeIndex )
import GHC.Iface.Ext.Utils (recoverFullType)
import GHC.Iface.Type (IfaceTyCon(..), IfaceTyLit(..))
import GHC.Types.Name (Name, nameOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Data.FastString (unpackFS)
#if MIN_VERSION_ghc(9,12,0)
import GHC.Data.FastString (LexicalFastString(..))
#endif

-- A normalized rendering of a GHC type, e.g. "Int", "[Int]", "Num a => a -> a -> a".
type TypeKey = Text

renderTypeFromIndex :: Array TypeIndex HieTypeFlat -> TypeIndex -> TypeKey
renderTypeFromIndex arr i = renderTypeKey (recoverFullType i arr)

renderTypeKey :: HieTypeFix -> TypeKey
renderTypeKey ty =
  let (vars, body) = stripForall ty
      tidyMap      = buildTidyMap vars
  in renderTy tidyMap 0 body

-- | Render the same type as a Hoogle query string (prefixed with "::").
renderHoogleQuery :: HieTypeFix -> Text
renderHoogleQuery ty = ":: " <> renderTypeKey ty

-- ----------------------------------------------------------------------------
-- forall stripping and tidy-name assignment

stripForall :: HieTypeFix -> ([Name], HieTypeFix)
stripForall = go []
  where
    go acc (Roll (HForAllTy ((n, _), _) inner)) = go (n : acc) inner
    go acc t                                    = (reverse acc, t)

buildTidyMap :: [Name] -> Map Name Text
buildTidyMap names =
  Map.fromList (zip names (map letter [0..]))
  where
    letter k =
      let (q, r) = k `divMod` 26
          base   = T.singleton (toEnum (fromEnum 'a' + r))
      in if q == 0 then base else base <> T.pack (show q)

-- ----------------------------------------------------------------------------
-- core renderer

-- precedence levels:
--   0 = top
--   1 = right of (=>)
--   2 = arg position of (->)
--   3 = type-application argument
renderTy :: Map Name Text -> Int -> HieTypeFix -> Text
renderTy tm prec (Roll t) = case t of
  HTyVarTy n ->
    case Map.lookup n tm of
      Just nm -> nm
      Nothing -> T.pack (occNameString (nameOccName n))

  HTyConApp tc (HieArgs args) ->
    let conName = T.pack (occNameString (nameOccName (ifaceTyConName tc)))
        argTys  = [ a | (vis, a) <- args, vis ]
    in case (T.unpack conName, argTys) of
         ("[]",   [a]) -> "[" <> renderTy tm 0 a <> "]"
         ("List", [a]) -> "[" <> renderTy tm 0 a <> "]"
         (")",  _)     -> "()"
         -- GHC ≥ 9.10's HIE renders unit and tuples with internal names
         -- (`Unit`, `Tuple2`, …). Normalise to user-spelling so registry
         -- lookups (which key on `()` / `(a, b)`) hit.
         ("Unit", [])  -> "()"
         (con, as)
           | isTupleName con
           , not (null as)
           -> "(" <> T.intercalate ", " (map (renderTy tm 0) as) <> ")"
         (con,  [])    -> T.pack con
         (con,  as)    ->
           let body = T.intercalate " "
                        (T.pack con : map (renderTy tm 3) as)
           in parensIf (prec >= 3) body

  HAppTy a (HieArgs args) ->
    let argTys = [ x | (vis, x) <- args, vis ]
        body   = T.intercalate " "
                   (renderTy tm 3 a : map (renderTy tm 3) argTys)
    in parensIf (prec >= 3) body

  HFunTy _ a b ->
    let body = renderTy tm 2 a <> " -> " <> renderTy tm 1 b
    in parensIf (prec >= 2) body

  HQualTy ctx body ->
    renderCtx tm ctx <> " => " <> renderTy tm 0 body

  HForAllTy _ inner ->
    -- already stripped at top level, but tolerate inner foralls
    renderTy tm prec inner

  HLitTy (IfaceNumTyLit n)  -> T.pack (show n)
  -- GHC 9.12 wraps `IfaceStrTyLit`'s payload in `LexicalFastString`;
  -- earlier versions used a bare `FastString`. CPP-guard to peel
  -- whichever wrapper applies before calling `unpackFS`.
#if MIN_VERSION_ghc(9,12,0)
  HLitTy (IfaceStrTyLit (LexicalFastString s)) -> T.pack (show (unpackFS s))
#else
  HLitTy (IfaceStrTyLit s)  -> T.pack (show (unpackFS s))
#endif
  HLitTy (IfaceCharTyLit c) -> T.pack (show c)

  HCastTy a    -> renderTy tm prec a
  HCoercionTy  -> "<coercion>"

renderCtx :: Map Name Text -> HieTypeFix -> Text
renderCtx tm c@(Roll inner) = case inner of
  -- A tuple of constraints renders without the outer parens? For simplicity,
  -- always wrap tuples; single constraints stay bare.
  HTyConApp tc (HieArgs args)
    | isTupleCon tc ->
        "(" <> T.intercalate ", "
                 (map (renderTy tm 0) [ a | (vis, a) <- args, vis ])
            <> ")"
  _ -> renderTy tm 1 c

isTupleCon :: IfaceTyCon -> Bool
isTupleCon tc =
  let s = occNameString (nameOccName (ifaceTyConName tc))
  in case s of
       '(':rest -> all (`elem` (",)" :: String)) rest
       _        -> isTupleName s

-- | `Tuple2`, `Tuple3`, … — GHC's internal tycon names for the n-ary
-- tuple type constructors. Matched here so renderTy can spell them as
-- `(a, b)` etc. for downstream registry/Hoogle key matching.
isTupleName :: String -> Bool
isTupleName s = case s of
  'T':'u':'p':'l':'e':n@(_:_) -> all isDigit n
  _                           -> False

parensIf :: Bool -> Text -> Text
parensIf False t = t
parensIf True  t = "(" <> t <> ")"

