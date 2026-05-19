{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | TcM-driven type inference for use sites the HIE-only heuristics
-- in `HieFuzz.Walk` can't resolve.
--
-- Specifically: a polymorphic `Nothing :: forall a. Maybe a` carries the
-- forall in HIE, so the ancestor walk can only resolve the inner `T` when
-- some enclosing AST node has already been instantiated to `Maybe T`.
-- After typechecking, GHC has solved the constraint at the use site and
-- the typed-AST expression's type is the monomorphic instantiation.
--
-- We walk `tcg_binds` (the typechecked top-level bindings) generically
-- via Data.Data, find any `LHsExpr GhcTc` whose source span equals the
-- target, and return the rendered inner type when that expression's
-- type is `Maybe <concrete>`. Returns `Nothing` for genuinely
-- polymorphic positions (no caller substitutes `undefined`).
module HieFuzz.TcInfer
  ( firstMaybeInnerTypeFromTcg
  ) where

import Data.Data (Data, gmapQ, cast)
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Text as T
import Data.Text (Text)

import GHC.Tc.Types (TcGblEnv(..))
import GHC.Hs (LHsExpr, HsExpr, GhcTc)
import GHC.Parser.Annotation (locA)
import GHC.Types.SrcLoc (RealSrcSpan, SrcSpan(..), unLoc, getLoc)
import GHC.Core.Type (Type, splitTyConApp_maybe)
import GHC.Core.TyCon (tyConName)
import GHC.Types.Name (nameOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Utils.Outputable (showSDocUnsafe, ppr)

#if MIN_VERSION_ghc(9,8,0)
import GHC.Hs.Syn.Type (hsExprType)
#else
import GHC.Types.Var (varType, Var)
#endif

-- | If a typed expression at the given span resolves to `Maybe T` for
-- some `T` without free type variables, return `T` rendered as Text.
firstMaybeInnerTypeFromTcg :: TcGblEnv -> RealSrcSpan -> Maybe Text
firstMaybeInnerTypeFromTcg tcg target =
  let tys = exprTypesAt target (tcg_binds tcg)
  in listToMaybe (mapMaybe maybeInnerOfType tys)

#if MIN_VERSION_ghc(9,8,0)
-- 9.8+ has a dedicated entry point for the typed-expression type.
-- Find every LHsExpr GhcTc at the target span and read its type
-- via `hsExprType` (which applies any HsWrapper transformations
-- on the way).
exprTypesAt :: Data a => RealSrcSpan -> a -> [Type]
exprTypesAt target = map hsExprType . collectExprsAt target
#else
-- Pre-9.8 GHC lacks `GHC.Hs.Syn.Type.hsExprType`. A faithful port
-- duplicates the per-HsExpr-constructor case analysis from upstream
-- (~300 lines). For our narrow need — finding the `Maybe T`
-- instantiation at a `Nothing` use site — we approximate by reading
-- the type of every typed `Var` (i.e. `Id`) at or under the target
-- span. When the constraint solver has pinned `Maybe T` at the use
-- site, *some* descendant `Var` carries that monomorphic
-- instantiation (the wrapper-applied Nothing_id; or the parent
-- expression's resulting Id). The caller's `maybeInnerOfType`
-- filter discards anything not of `Maybe`-shape, so over-collecting
-- is harmless.
exprTypesAt :: Data a => RealSrcSpan -> a -> [Type]
exprTypesAt target tree =
  let exprs = collectExprsAt target tree
  in concatMap (collectVarTypes target) exprs

collectVarTypes :: forall a. Data a => RealSrcSpan -> a -> [Type]
collectVarTypes target = goAny
  where
    goAny :: forall b. Data b => b -> [Type]
    goAny x = case cast x :: Maybe Var of
      Just v  -> [varType v]
      Nothing -> concat (gmapQ goAny x)
    -- target unused in the 9.6 fallback shape: we already restricted
    -- to expressions at the span before calling this helper.
    _ = target
#endif

-- | Find every `LHsExpr GhcTc` whose attached span equals the target,
-- via a generic `Data.Data` traversal of the typed-binding tree.
-- We keep every exact-span match and let the caller pick the first
-- whose type rendering passes the "Maybe <concrete>" filter — this
-- lets us tolerate GHC variants where the same span appears on
-- multiple wrapped expressions.
collectExprsAt :: forall a. Data a => RealSrcSpan -> a -> [HsExpr GhcTc]
collectExprsAt target = goAny
  where
    goAny :: forall b. Data b => b -> [HsExpr GhcTc]
    goAny x = case cast x :: Maybe (LHsExpr GhcTc) of
      Just le ->
        let e    = unLoc le
            here = if spanIsRealEq (locA (getLoc le)) target then [e] else []
        in here ++ concat (gmapQ goAny e)
      Nothing -> concat (gmapQ goAny x)

spanIsRealEq :: SrcSpan -> RealSrcSpan -> Bool
spanIsRealEq (RealSrcSpan s _) t = s == t
spanIsRealEq _                 _ = False

maybeInnerOfType :: Type -> Maybe Text
maybeInnerOfType ty = case splitTyConApp_maybe ty of
  Just (tc, [arg])
    | occNameString (nameOccName (tyConName tc)) == "Maybe"
    -> let rendered = T.pack (showSDocUnsafe (ppr arg))
       in if hasFreeTyVar rendered || T.null (T.strip rendered)
            then Nothing
            else Just (T.strip rendered)
  _ -> Nothing

-- Mirror of HieFuzz.Walk's `hasFreeVarText` so the two inference paths
-- agree on what "concrete" means.
hasFreeTyVar :: Text -> Bool
hasFreeTyVar ty = any tokenIsTyVar (T.words ty)
  where
    tokenIsTyVar tok = case T.unpack tok of
      ""    -> False
      (c:_) -> c >= 'a' && c <= 'z'
