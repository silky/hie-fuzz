{-# LANGUAGE OverloadedStrings #-}
module HieFuzz.Walk
  ( Hole(..)
  , HoleKind(..)
  , ExprPattern(..)
  , findFunctionSpan
  , listFunctionNames
  , listFunctionTypes
  , findHoles
  ) where

import Control.Monad (guard)
import Data.Array (Array)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import Data.Maybe (mapMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import qualified Data.Text as T
import Data.Text (Text)

import HieFuzz.Splice (spanToByteRange, ByteRange(..))

import GHC.Iface.Ext.Types
  ( HieFile(..), HieAST(..), HieASTs(..)
  , NodeInfo(..), SourcedNodeInfo(..), NodeAnnotation(..), NodeOrigin(..)
  , IdentifierDetails(..)
  , TypeIndex, HieTypeFlat
  , ContextInfo(..)
  , identInfo, identType
  )
import GHC.Iface.Ext.Utils (recoverFullType)
import GHC.Data.FastString (unpackFS)
import GHC.Tc.Types (TcGblEnv)
import GHC.Types.Name (nameOccName, nameModule_maybe)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.SrcLoc (RealSrcSpan, containsSpan)
import GHC.Unit.Module (moduleNameString, moduleName)

import HieFuzz.Registry (defaultValueFor')
import HieFuzz.TcInfer (firstMaybeInnerTypeFromTcg)
import HieFuzz.Type (renderTypeKey)

-- | A "hole" we've identified: a place in the source that has a known type
-- and which we know how to mutate.
data Hole = Hole
  { holeSpan      :: !RealSrcSpan
  , holeKind      :: !HoleKind
  , holeType      :: !Text          -- normalized rendering for matching
  , holeSource    :: !String        -- the original source text in the span
  , holeInSection :: !Bool          -- ^ True iff some ancestor AST node is
                                    -- HsSection{L,R}. Used to suppress `-`
                                    -- as a swap (which Haskell would parse
                                    -- as `negate`, not a section).
  } deriving (Show)

data HoleKind
  = LitHole                  -- HsLit / HsOverLit
  | IdHole !String !String   -- (module name, identifier OccName) for external use
  | LocalIdHole !String ![String]
    -- ^ A use of a locally-bound name with its same-typed peers in scope.
    -- The first String is this hole's name (for diagnostic dumps); the
    -- list is the candidate replacements. `pickReplacement` chooses one.
    -- This is the SVR (Scalar Variable Replacement) mutation, the most
    -- common mutation-testing operator and the one HIE/Hoogle alone
    -- can't synthesize because locals aren't in any package db.
  | ExprHole !ExprPattern    -- recognized sub-expression with a hardcoded rewrite
  deriving (Show)

-- | An expression-level mutation pattern. The walker matches the shape and
-- the engine consults `exprRewrite` for the replacement text. Add an entry
-- here when you want to teach the fuzzer about a new whole-expression
-- rewrite that doesn't fit the identifier-substitution model.
--
-- Patterns carry the source spans of any sub-expressions the rewrite needs
-- to splice back in (rather than re-slicing the AST at rewrite time).
data ExprPattern
  = JustApp
    -- ^ `Just <arg>` rewrites to `Nothing` (constant; discards arg).
  | NothingExpr !Text
    -- ^ `Nothing` rewrites to `(Just <concrete-sample>)`. The Text
    -- is the rendered inner type (e.g. `"Int"`). The matcher only
    -- emits this hole when:
    --   * a concrete inner type can be inferred (ancestor AST,
    --     `TcGblEnv`, or a local binder — bare type variables are
    --     refused), AND
    --   * the registry has a sample value for that inner type
    --     (`defaultValueFor'`).
    -- We never fall back to `Just undefined`: every emitted mutation
    -- is a real evaluable expression.
  | NotDrop !RealSrcSpan
    -- ^ `not <arg>` rewrites to `<arg>`. Span covers the argument.
  | NegateDrop !RealSrcSpan
    -- ^ `negate <arg>` or `- <arg>` rewrites to `<arg>`. Span covers arg.
  | ArithIdentity !RealSrcSpan
    -- ^ `x + 0` / `x - 0` / `x * 1` rewrites to `x`. Span covers x.
  | TupleSwap !RealSrcSpan !RealSrcSpan
    -- ^ `(a, b)` rewrites to `(b, a)`. Two spans cover a and b.
  | ListElementDrop !RealSrcSpan
    -- ^ `[a, b, c]` rewrites to a sub-list with one element removed.
    -- The span covers the to-keep portion of the original list literal.
  | ArithSeqNudge !RealSrcSpan !Int
    -- ^ `[a..b]` rewrites to `[a..b+delta]` for some non-zero delta.
    -- Span covers the upper bound; Int is the delta.
  | LambdaToId
    -- ^ `\x -> x` collapses to `id`. The matcher confirms the lambda's
    -- one-parameter binding is also its only-use in the body.
  | CaseArmSwap !RealSrcSpan !RealSrcSpan
    -- ^ Two case-arm spans to swap. The hole's outer span covers the whole
    -- `HsCase` so the rewrite re-emits the source with the two regions
    -- exchanged.
  | PatWildcard
    -- ^ Replace a VarPat-bound name with `_`. Only emitted when the bound
    -- name is unused in the function body (HIE's `Use` context info
    -- markers are absent for it). The hole span covers just the name.
  | FromIntegralDrop !RealSrcSpan
    -- ^ `fromIntegral <arg>` -> `<arg>`. The argument's span. Useful to
    -- test whether code relies on a width conversion that, when removed,
    -- still typechecks (i.e., the conversion was a no-op anyway).
  | SeqDrop !RealSrcSpan
    -- ^ `seq <forcing-arg> <value>` -> `<value>`. The second argument's
    -- span. Tests whether code depends on the strictness annotation;
    -- common when `seq` is used for performance, not correctness.
  | BangDrop !RealSrcSpan
    -- ^ `!x` pattern -> `x` pattern. The name's span. Drops the
    -- bang-annotation strictness from a pattern binder. Risky when
    -- downstream code relies on the value being WHNF at bind time.
  | AndThenDrop !RealSrcSpan
    -- ^ `a >> b` -> `b`. The span covers `b`. Drops the first action of
    -- a monadic sequence; safe type-wise because `>>` has type
    -- `m _ -> m b -> m b`. Tests whether the side effects of `a` matter.
    -- Same idea as SeqDrop but for `>>` / `*>` instead of `seq`.
  | DoStmtDrop !RealSrcSpan !RealSrcSpan
    -- ^ Drop a non-last `BodyStmt` from a `do`-block. First span is the
    -- whole do-block; second span is the statement to drop (a body
    -- expression of type `m _`). Only BodyStmts are dropped -- BindStmts
    -- could be referenced later.
  | ActionDrop
    -- ^ `mapM_ f xs` / `forM_ xs f` / `traverse_ f xs` / `for_ xs f` /
    -- `sequence_ xs` -> `pure ()`. Type-safe: each LHS has result type
    -- `m ()`; `pure () :: Applicative f => f ()` matches when used in a
    -- monadic context (and all monads are applicative). Tests whether
    -- the iteration's side effects are observable.
  | RecordFieldSwap !RealSrcSpan !RealSrcSpan
    -- ^ Two record-update field spans of the same type, swapped.
    -- `r { fA = x, fB = y }` -> `r { fA = y, fB = x }` when fA and fB
    -- both have the same type. Hole outer-span is the whole record-update;
    -- the two spans cover the two `value` regions.
  | LambdaEtaReduce !RealSrcSpan
    -- ^ `\x -> f x` collapses to `f`. The matcher confirms the lambda's
    -- single parameter is applied as the sole argument to `f`, and `f`
    -- doesn't itself mention the parameter (no eta-cycle). The span
    -- covers the function `f` whose source text becomes the rewrite.
  | LetInline !RealSrcSpan ![RealSrcSpan] !RealSrcSpan
    -- ^ `let x = e in body` rewrites to `body` with every use-occurrence
    -- of `x` replaced by `(e)`. Type-safe (substituting `e` at every
    -- `x` site preserves typability), though it may change sharing.
    --   * First  span: `e` (right-hand side of the binding)
    --   * Second list: every span in body where `x` is used
    --   * Third  span: the whole body (what we emit, post-substitution)
  | CaseKnownConCollapse ![(RealSrcSpan, RealSrcSpan)] !RealSrcSpan
    -- ^ `case Ctor a1 a2 of Ctor v1 v2 -> body; …` collapses to
    -- `let v1 = a1; v2 = a2 in body`. The list pairs each constructor
    -- argument span with the corresponding pattern-variable name span
    -- (we slice the var name from source). The final span is the
    -- selected arm's body. Empty list = nullary constructor (just emit
    -- body verbatim).
  deriving (Show, Eq)

-- | Find the span of a top-level function binding by name.
findFunctionSpan :: String -> HieFile -> Maybe RealSrcSpan
findFunctionSpan name hf =
  go (concatMap allNodes (Map.elems (getAsts (hie_asts hf))))
  where
    allNodes n = n : concatMap allNodes (nodeChildren n)
    go [] = Nothing
    go (n:rest)
      | isFunBindFor name n = Just (nodeSpan n)
      | otherwise           = go rest

-- | Every top-level function name bound by a `FunBind` in the file,
-- in source order, deduplicated. "Top-level" means a direct child of
-- the module's AST root (not nested inside a where-clause, let, lambda,
-- do-block, or class/instance method body). Used by `--list` to
-- enumerate mutation targets.
listFunctionNames :: HieFile -> [String]
listFunctionNames hf =
  uniqOrdered
    [ nm
    | ast <- Map.elems (getAsts (hie_asts hf))
    , n   <- nodeChildren ast
    , Just nm <- [funBindName n]
    ]
  where
    uniqOrdered = go Set.empty
      where
        go _    []     = []
        go seen (x:xs)
          | Set.member x seen = go seen xs
          | otherwise         = x : go (Set.insert x seen) xs

-- | Top-level FunBind `(name, rendered-type-key)` pairs in source order.
-- Used by `pickId`'s candidate-discovery pipeline: when the hole's
-- type involves a domain type Hoogle can't see, we look for other
-- top-level bindings in the same module with the same type and offer
-- them as swap candidates.
listFunctionTypes :: HieFile -> [(String, Text)]
listFunctionTypes hf =
  let tyArr = hie_types hf
  in [ entry
     | ast <- Map.elems (getAsts (hie_asts hf))
     , n   <- nodeChildren ast
     , Just entry <- [funBindNameAndType tyArr n]
     ]

-- | If the node is a `FunBind`, return `(name, rendered-type)` for the
-- binding. Mirrors `funBindName`'s detection logic and additionally
-- reads `identType` off the binding-site identifier.
funBindNameAndType :: Array TypeIndex HieTypeFlat -> HieAST TypeIndex -> Maybe (String, Text)
funBindNameAndType tyArr (Node sni _ kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "FunBind" (nodeAnnotations ni))
  case
    [ (occNameString (nameOccName nm), renderTypeKey (recoverFullType ti tyArr))
    | kid <- kids ++ concatMap nodeChildren kids
    , let kni = Map.lookup SourceInfo (getSourcedNodeInfo (case kid of Node s _ _ -> s))
    , Just nf <- [kni]
    , (Right nm, dets) <- Map.toList (nodeIdentifiers nf)
    , any isBindingCtx (Set.toList (identInfo dets))
    , ti <- maybeToList (identType dets)
    ] of
    (e:_) -> Just e
    []    -> Nothing
  where
    isBindingCtx ci = case ci of
      MatchBind      -> True
      ValBind {}     -> True
      PatternBind {} -> True
      Decl {}        -> True
      _              -> False

-- | If the node is a `FunBind`, return the name it binds (from HIE's
-- `ContextInfo` markers). Mirrors `isFunBindFor`'s detection.
funBindName :: HieAST a -> Maybe String
funBindName (Node sni _ kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "FunBind" (nodeAnnotations ni))
  case
    [ occNameString (nameOccName nm)
    | kid <- kids ++ concatMap nodeChildren kids
    , let kni = Map.lookup SourceInfo (getSourcedNodeInfo (case kid of Node s _ _ -> s))
    , Just nf <- [kni]
    , (Right nm, dets) <- Map.toList (nodeIdentifiers nf)
    , any isBindingCtx (Set.toList (identInfo dets))
    ] of
    (n:_) -> Just n
    []    -> Nothing
  where
    isBindingCtx ci = case ci of
      MatchBind      -> True
      ValBind {}     -> True
      PatternBind {} -> True
      Decl {}        -> True
      _              -> False

-- | A FunBind node "is for" a given function name iff one of its
-- descendants binds (not merely uses) that name. We use HIE's
-- `ContextInfo` markers to distinguish bindings from references:
-- `MatchBind` / `ValBind` / `Decl _ _` are binding sites; `Use` is a
-- reference. Without this check we'd match any FunBind whose *body*
-- mentions the function name -- which mis-targets functions that call
-- the one we asked for.
isFunBindFor :: String -> HieAST a -> Bool
isFunBindFor name (Node sni _ kids) =
  case Map.lookup SourceInfo (getSourcedNodeInfo sni) of
    Nothing -> False
    Just ni
      | not (hasAnnot "FunBind" (nodeAnnotations ni)) -> False
      | otherwise -> any nodeBindsName (kids ++ deepKids kids)
  where
    deepKids = concatMap nodeChildren

    nodeBindsName (Node sni' _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sni') of
      Nothing  -> False
      Just ni' -> any matchBind (Map.toList (nodeIdentifiers ni'))

    matchBind (Right nm, dets)
      | occNameString (nameOccName nm) == name
      , any isBindingCtx (Set.toList (identInfo dets))
      = True
    matchBind _ = False

    isBindingCtx ci = case ci of
      MatchBind     -> True
      ValBind {}    -> True
      PatternBind {} -> True
      Decl {}       -> True
      _             -> False

hasAnnot :: String -> Set NodeAnnotation -> Bool
hasAnnot c = any matches . Set.toList
  where matches (NodeAnnotation cstr _) = unpackFS cstr == c

-- | Walk a HieFile, restricting to the given span, and emit Holes.
--
-- `mTcg` is `Just` when the rich GHC-API compile succeeded; the matchers
-- use it to resolve types HIE can only see polymorphically (notably
-- `Nothing`-position holes). When `Nothing`, the matchers fall back to
-- the pre-existing HIE-only heuristics.
findHoles
  :: ByteString           -- source bytes (for literal-value checks)
  -> Set String           -- imported-unqualified module names (Prelude implicit)
  -> Maybe TcGblEnv       -- typechecked AST (when rich compile succeeded)
  -> RealSrcSpan          -- the function span
  -> HieFile
  -> [Hole]
findHoles src importSet0 mTcg bodySpan hf =
  concatMap (walkAst Map.empty preludeVisible False []) asts
  where
    tyArr   = hie_types hf
    asts    = Map.elems (getAsts (hie_asts hf))
    curMod  = moduleNameString (moduleName (hie_module hf))
    -- Same-module identifiers always count as in-scope. Without this,
    -- `externalIdent` would reject every reference to a sibling
    -- top-level binding (the current module isn't in its own
    -- importSet) and `pickId`'s module-local candidate source would
    -- never fire.
    importSet = Set.insert curMod importSet0
    -- `LambdaToId` rewrites to `id`; only safe when Prelude (or an
    -- alt-Prelude that re-exports `id`) is in scope.
    preludeVisible =
      Set.member "Prelude" importSet
      || any (`Set.member` importSet)
             ["Protolude", "Relude", "Prelude.Compat", "ClassyPrelude", "Universum", "RIO"]
    -- Pre-pass: collect every OccName whose use context info contains
    -- `Use`. PatWildcard then fires only for VarPats whose name is
    -- absent from this set -- i.e., bound but never referenced.
    usedNames = collectUsedNames bodySpan asts
    -- Pre-pass: collect name -> type for every locally-bound VarPat,
    -- regardless of where it lives in the AST. The use-site SVR check
    -- consults this when the use-site HsVar's identType is empty (HIE
    -- often elides type info on uses; bindings always carry it).
    localTypes = collectLocalNameTypes tyArr bodySpan asts
    -- `inSection` tracks whether some strict ancestor was an HsSection node.
    -- `ancestorTys` is the list of every ancestor node's rendered type, in
    -- innermost-first order. We use it to infer concrete instantiations for
    -- expression patterns whose own node carries only a polymorphic type
    -- (e.g. a bare `Nothing` has HIE type `Maybe a`; the enclosing GRHS
    -- node carries the actual `Maybe Int` from the function signature).
    walkAst scope preludeVis inSec ancestorTys n@(Node sni s kids)
      | not (containsSpan bodySpan s) =
          concatMap (walkAst scope preludeVis inSec ancestorTys) kids
      | otherwise =
          let inSec'    = inSec || isSectionAnn sni
              ownTys    = case Map.lookup SourceInfo (getSourcedNodeInfo sni) of
                            Nothing -> []
                            Just ni -> map (renderTypeKey . flip recoverFullType tyArr)
                                           (nodeType ni)
              ancestors' = ownTys ++ ancestorTys
              -- Extend the scope with locals introduced by *this* node's
              -- pattern-binders, so descendants (i.e. the body) see them.
              -- This honors Haskell's lexical scope: only ancestors --
              -- not siblings or unrelated cousins -- contribute peers.
              newBindings = collectBindingsAt tyArr n
              scope'      = foldr (\(ty, nm) -> Map.insertWith (++) ty [nm]) scope newBindings
              recurse    = concatMap (walkAst scope' preludeVis inSec' ancestors') kids
          in case classifyParenNegLit tyArr n of
               -- HsPar(NegApp(HsLit ..)) collapses into a single LitHole whose
               -- span covers the surrounding parens. This avoids producing
               -- nested wrappers like `(-(-7))` when the QC sampler returns a
               -- negative replacement. The subtree's inner literal would be
               -- ambiguous with this hole, so we DO skip recursion here.
               Just h  -> [h { holeInSection = inSec' }]
               Nothing ->
                 -- Expression-level patterns (e.g. `Just <arg>` -> `Nothing`)
                 -- emit an ExprHole that overlaps the regular per-node holes
                 -- inside. We still recurse so the inner IdHole on `Just`
                 -- (and any literals inside <arg>) remain candidates; the
                 -- random shuffle then chooses one. The splice operates on
                 -- one hole at a time, so overlapping spans don't conflict.
                 let exprHere = case classifyExprPattern tyArr localTypes mTcg src preludeVis usedNames ancestors' n of
                                  Just h  -> [h { holeInSection = inSec' }]
                                  Nothing -> []
                     here     = case classifyLocalUse tyArr localTypes scope n of
                                  Just h  -> [h { holeInSection = inSec' }]
                                  Nothing -> []
                     ext      = case classifyNode importSet tyArr n of
                                  Nothing -> []
                                  Just h  -> [h { holeInSection = inSec' }]
                 in exprHere ++ here ++ ext ++ recurse

    isSectionAnn sni = case Map.lookup SourceInfo (getSourcedNodeInfo sni) of
      Nothing -> False
      Just ni ->
        let anns = nodeAnnotations ni
        in hasAnnot "SectionL" anns || hasAnnot "SectionR" anns

-- | When the walker enters certain binding-introducing nodes (Match,
-- HsLam, HsLet, BindStmt, ...), collect the (type-key, name) pairs for
-- every VarPat in the *bindings* (NOT the body). These get added to the
-- inherited scope before descending. We treat any descendant VarPat that
-- doesn't itself live under a nested binding scope as belonging to this
-- scope -- a conservative over-approximation that's correct for the
-- standard FunBind/HsLam/HsLet shapes (their VarPats are immediate
-- children of their pattern/value-binder sub-trees).
--
-- Crucially: we DO NOT descend into nested binding scopes (FunBind,
-- PatBind, HsLam, HsLet, HsCase). Those introduce their own scopes;
-- their VarPats aren't visible from this node.
collectBindingsAt
  :: Array TypeIndex HieTypeFlat
  -> HieAST TypeIndex
  -> [(Text, String)]
collectBindingsAt tyArr (Node sni _ kids) = case Map.lookup SourceInfo (getSourcedNodeInfo sni) of
  Nothing -> []
  Just ni
    | introducesScope (nodeAnnotations ni) ->
        concatMap (gatherVarPats tyArr) kids
    | otherwise -> []
  where
    introducesScope anns =
      hasAnnot "FunBind"   anns
      || hasAnnot "PatBind" anns
      || hasAnnot "Match"   anns
      || hasAnnot "HsLam"   anns
      || hasAnnot "HsLet"   anns
      || hasAnnot "HsValBinds" anns
      -- BindStmt / LetStmt are deliberately EXCLUDED. Their pattern
      -- binders are in scope for *subsequent* statements, but our
      -- walker propagates scope to descendants only (not to siblings).
      -- Treating BindStmt as a scope-introducer would put the binding
      -- in scope for its OWN source expression (the wrong direction),
      -- producing leaks like `node <- flatNodes ast` -> `flatNodes node`.

-- | Pre-pass: collect (OccName, type-key) pairs for every local binding
-- in the function body. Includes VarPats from FunBind / Match / HsLam /
-- HsLet / BindStmt etc. -- effectively, every place a fresh local name
-- is introduced. We don't try to be scope-aware here; the *scope* check
-- happens in `walkAst`'s descent. This is just a name -> type lookup
-- so use-sites can find their type when HIE elides it from `identType`
-- on the use HsVar.
collectLocalNameTypes
  :: Array TypeIndex HieTypeFlat
  -> RealSrcSpan
  -> [HieAST TypeIndex]
  -> Map.Map String Text
collectLocalNameTypes tyArr bodySpan = foldr (Map.union . go) Map.empty
  where
    go (Node sni s kids)
      | not (containsSpan bodySpan s) = foldr (Map.union . go) Map.empty kids
      | otherwise =
          let -- A node yields a binding-name -> type entry if it either
              -- (a) carries the VarPat annotation (pattern binder), or
              -- (b) any of its named identifiers has a binding ContextInfo
              -- (ValBind/PatternBind/MatchBind/Decl) -- which covers the
              -- empty-annotation binder children that FunBind / let-binding
              -- structures use. This lets us pick up `let m = …` and
              -- `where m = …` binders, not just `\m -> …` patterns.
              here = case Map.lookup SourceInfo (getSourcedNodeInfo sni) of
                Nothing -> Map.empty
                Just ni
                  | hasAnnot "VarPat" (nodeAnnotations ni)
                  -> Map.fromList (entries ni)
                  | otherwise
                  -> Map.fromList
                       [ entry
                       | entry@(_, _) <- entries ni
                       , (Right _, dets) <- Map.toList (nodeIdentifiers ni)
                       , any isBindingCtx (Set.toList (identInfo dets))
                       ]
              entries ni =
                [ (occNameString (nameOccName nm),
                   renderTypeKey (recoverFullType ti tyArr))
                | (Right nm, dets) <- Map.toList (nodeIdentifiers ni)
                , ti <- maybeToList (identType dets)
                ]
              kidsBindings = foldr (Map.union . go) Map.empty kids
          in here `Map.union` kidsBindings

    isBindingCtx ci = case ci of
      MatchBind      -> True
      ValBind {}     -> True
      PatternBind {} -> True
      Decl {}        -> True
      _              -> False

-- | Pre-pass: collect every OccName that appears with a `Use` ContextInfo
-- marker anywhere in the function body. PatWildcard then fires only on
-- VarPat bindings whose name is NOT in this set.
collectUsedNames :: RealSrcSpan -> [HieAST TypeIndex] -> Set String
collectUsedNames bodySpan = foldr (Set.union . go) Set.empty
  where
    go (Node sni s kids)
      | not (containsSpan bodySpan s) = foldr (Set.union . go) Set.empty kids
      | otherwise =
          let here = case Map.lookup SourceInfo (getSourcedNodeInfo sni) of
                Nothing -> Set.empty
                Just ni -> Set.fromList
                  [ occNameString (nameOccName nm)
                  | (Right nm, dets) <- Map.toList (nodeIdentifiers ni)
                  , any isUse (Set.toList (identInfo dets))
                  ]
              kidsUses = foldr (Set.union . go) Set.empty kids
          in here `Set.union` kidsUses

    -- A `Use` marker on the identifier means it's referenced (not just
    -- bound). Other markers we care to exclude: `PatternBind`, `MatchBind`,
    -- `Decl`, `RecField` (those are binding sites, not references).
    isUse Use = True
    isUse _   = False

-- | Match a `VarPat` whose bound OccName is absent from the usedNames set.
-- The hole span covers the name itself (a VarPat's nodeSpan is exactly
-- its identifier), so the splice replaces `x` with `_`.
matchPatWildcard :: Set String -> HieAST TypeIndex -> Maybe Hole
matchPatWildcard usedNames (Node sni s _) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "VarPat" (nodeAnnotations ni))
  let boundNames =
        [ occNameString (nameOccName nm)
        | (Right nm, _) <- Map.toList (nodeIdentifiers ni)
        ]
  case boundNames of
    [nm] -> do
      guard (not (Set.member nm usedNames))
      pure (Hole s (ExprHole PatWildcard) "" "" False)
    _    -> Nothing

-- | Find every VarPat in this subtree, but stop at nested binding scopes
-- (so siblings of `double` don't see `negative`'s bound `x`).
gatherVarPats
  :: Array TypeIndex HieTypeFlat
  -> HieAST TypeIndex
  -> [(Text, String)]
gatherVarPats tyArr = go
  where
    go (Node sni _ ks) = case Map.lookup SourceInfo (getSourcedNodeInfo sni) of
      Nothing -> concatMap go ks
      Just ni
        | hasAnnot "VarPat" (nodeAnnotations ni) ->
            [ (renderTypeKey (recoverFullType ti tyArr), occNameString (nameOccName nm))
            | (Right nm, dets) <- Map.toList (nodeIdentifiers ni)
            , ti <- maybeToList (identType dets)
            ]
        | isNestedScopeBoundary (nodeAnnotations ni) ->
            -- Don't recurse into a nested scope -- its bound names aren't
            -- in scope for siblings.
            []
        | otherwise -> concatMap go ks

    -- gatherVarPats must stop at any node that introduces its own
    -- scope -- otherwise bindings from nested scopes leak into the
    -- outer one. List comprehensions / do-blocks / case-alts /
    -- where-clauses all bind names that don't escape their construct.
    isNestedScopeBoundary anns =
      hasAnnot "FunBind"    anns
      || hasAnnot "PatBind"   anns
      || hasAnnot "HsLam"     anns
      || hasAnnot "Match"     anns
      || hasAnnot "HsLet"     anns
      || hasAnnot "LetStmt"   anns
      || hasAnnot "HsDo"      anns
      || hasAnnot "BindStmt"  anns
      || hasAnnot "StmtLR"    anns
      || hasAnnot "HsValBinds" anns
      || hasAnnot "HsCase"    anns

-- | If the node is a HsVar pointing at a local (a `(local)x` identifier)
-- and the scope holds same-typed peers, emit a `LocalIdHole` listing them.
--
-- We need the use-site's type to look up peers. HIE's `identType` is set
-- on bindings but often empty on uses. We try identType first; if that
-- fails, we look up the name in `localTypes` (collected from binding
-- sites in a pre-pass).
classifyLocalUse
  :: Array TypeIndex HieTypeFlat
  -> Map.Map String Text          -- name -> rendered type-key
  -> Map.Map Text [String]        -- type-key -> in-scope names
  -> HieAST TypeIndex
  -> Maybe Hole
classifyLocalUse tyArr localTypes scope (Node sni s _) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsVar" (nodeAnnotations ni))
  -- Skip record-pun nodes (`Box { contents, count }`) — the local
  -- variable name doubles as the field name, so swapping a different
  -- local in only changes the pun's value-side and creates
  -- `{ count, count }` (duplicate field, missing field). See
  -- `isRecordFieldBind`.
  guard (not (isRecordFieldBind (nodeAnnotations ni)))
  -- Collect local names this node refers to. A local has
  -- nameModule_maybe == Nothing on its Name.
  let localRefs =
        [ (occNameString (nameOccName nm), dets)
        | (Right nm, dets) <- Map.toList (nodeIdentifiers ni)
        , Nothing <- [nameModule_maybe nm]
        ]
  case localRefs of
    [] -> Nothing
    ((thisName, dets):_) ->
      let -- Try identType from this use site first, then fall back to
          -- the binding site (recorded in localTypes during the pre-pass).
          mKey = case identType dets of
            Just ti -> Just (renderTypeKey (recoverFullType ti tyArr))
            Nothing -> Map.lookup thisName localTypes
      in case mKey of
           Nothing  -> Nothing
           Just key ->
             let peers = filter (/= thisName) (Map.findWithDefault [] key scope)
             in case peers of
                  []   -> Nothing
                  ps   -> Just (Hole s (LocalIdHole thisName ps) key "" False)

maybeToList :: Maybe a -> [a]
maybeToList = maybe [] (:[])

classifyNode
  :: Set String
  -> Array TypeIndex HieTypeFlat
  -> HieAST TypeIndex
  -> Maybe Hole
classifyNode importSet tyArr (Node sni s _) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  let anns = nodeAnnotations ni
  if isLit anns
    then do
      ti <- lastMaybe (nodeType ni)
      let key = renderTypeKey (recoverFullType ti tyArr)
      pure (Hole s LitHole key "" False)  -- source filled in by caller
    else if isVarExpr anns
      -- Under `NamedFieldPuns`, a record construction like
      -- `Box { contents, count }` parses with the field-pun nodes
      -- carrying BOTH the `HsVar` annotation AND `HsFieldBind`/
      -- `HsRecField`/`HsRecUpdField`. A swap at that position would
      -- emit `Box { Mod.testFoo, count }`, which isn't valid Haskell
      -- (the field name has to match an actual field of the record).
      -- Refuse to classify these as IdHoles; the field-binding role
      -- isn't a swappable expression.
      then if isRecordFieldBind anns
             then Nothing
             else case externalIdent importSet ni of
                    Nothing       -> Nothing
                    Just (m, occ) -> do
                      ti <- lastMaybe (nodeType ni)
                      let key = renderTypeKey (recoverFullType ti tyArr)
                      pure (Hole s (IdHole m occ) key "" False)
      else Nothing

isRecordFieldBind :: Set NodeAnnotation -> Bool
isRecordFieldBind anns =
  hasAnnot "HsFieldBind" anns
  || hasAnnot "HsRecField" anns
  || hasAnnot "HsRecUpdField" anns

-- | Recognize whole-expression mutation shapes. Dispatches to the per-
-- pattern matchers. Adding a new pattern: define the matcher, give it an
-- `ExprPattern` constructor (with any sub-spans the rewrite needs), and
-- add it to the `matchers` list below; then add the rewrite text to
-- `exprRewrite` in HieFuzz.hs.
classifyExprPattern
  :: Array TypeIndex HieTypeFlat
  -> Map.Map String Text   -- local name -> rendered type-key
  -> Maybe TcGblEnv        -- typed AST (for use-site type inference)
  -> ByteString
  -> Bool                  -- undefined visible (Prelude in scope)?
  -> Set String            -- OccNames whose `Use` markers we've seen
  -> [Text]                -- ancestor type stack
  -> HieAST TypeIndex
  -> Maybe Hole
classifyExprPattern tyArr localTypes mTcg src preludeVis usedNames ancestorTys n = firstJust matchers
  where
    matchers =
      [ matchJustApp n
      , matchNothingExpr mTcg localTypes ancestorTys n
      , matchNotDrop n
      , matchNegateDrop n
      , matchArithIdentity src n
      , matchTupleSwap tyArr ancestorTys n
      , matchListElementDrop n
      , matchArithSeqNudge n
      , if preludeVis then matchLambdaToId n  else Nothing
      , matchLambdaEtaReduce n
      , matchLetInline src n
      , matchCaseKnownCon n
      , matchCaseArmSwap n
      , matchPatWildcard usedNames n
      , matchFromIntegralDrop tyArr localTypes ancestorTys n
      , matchSeqDrop n
      , matchBangDrop n
      , matchRecordFieldSwap tyArr localTypes n
      , matchAndThenDrop n
      , matchDoStmtDrop n
      , matchActionDrop n
      ]
    firstJust = foldr (\x acc -> maybe acc Just x) Nothing

-- `Just <arg>`: HsApp whose function is the HsVar `GHC.Internal.Maybe.Just`.
matchJustApp :: HieAST TypeIndex -> Maybe Hole
matchJustApp (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsApp" (nodeAnnotations ni))
  case kids of
    [Node sniFn _ _, _] -> do
      niFn <- Map.lookup SourceInfo (getSourcedNodeInfo sniFn)
      guard (hasAnnot "HsVar" (nodeAnnotations niFn))
      guard (refersTo "GHC.Internal.Maybe.Just" niFn)
      pure (Hole s (ExprHole JustApp) "" "" False)
    _ -> Nothing

-- Bare `Nothing` reference: an HsVar pointing at the Maybe constructor.
-- Looks for a concrete `Maybe T` rendering by consulting (in priority):
--   1. The ancestor type stack (`ancestorTys`) -- this catches the
--      function-signature, formal-argument, and case-scrutinee cases
--      directly when HIE records the type at the use site or its parents.
--   2. The TcGblEnv path (`firstMaybeInnerTypeFromTcg`) -- looks up the
--      typed-AST expression at the use site and reads the solved type
--      from the typechecker's view. Catches genuinely polymorphic
--      positions the HIE ancestor stack can't resolve. Only consulted
--      when the rich GHC-API compile path produced a `TcGblEnv`.
--   3. The local-binder type map (`localTypes`) -- catches let-bound
--      Nothings whose ultimate type was inferred from a downstream use
--      (e.g. `let m = Nothing in case m of Just v -> v`). We require the
--      function's local Maybe-bindings to all agree on the same `T`;
--      if the function mixes `Maybe Int` and `Maybe Bool` locals we
--      refuse rather than guess.
-- If no path yields a *concrete* inner (i.e. every candidate type
-- still has a free type variable), we refuse to emit the hole.
-- And even when a concrete inner IS found, we additionally require
-- the registry to have a sample value for it (`defaultValueFor'`).
-- We never fall back to `Just undefined` — every emitted mutation
-- is a real, runtime-evaluable expression.
matchNothingExpr
  :: Maybe TcGblEnv
  -> Map.Map String Text
  -> [Text]
  -> HieAST TypeIndex
  -> Maybe Hole
matchNothingExpr mTcg localTypes ancestorTys (Node sni s _) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsVar" (nodeAnnotations ni))
  guard (refersTo "GHC.Internal.Maybe.Nothing" ni)
  innerTy <- firstMaybeInnerType ancestorTys
             `orElse` (mTcg >>= flip firstMaybeInnerTypeFromTcg s)
             `orElse` uniqueLocalMaybeInner localTypes
  -- Only emit the hole when the registry can produce a real sample
  -- value for the inner type. We deliberately do NOT fall back to
  -- `(Just undefined)` / `(Just (undefined :: T))`: every emitted
  -- mutation must be a concrete, runtime-evaluable expression, not a
  -- bottom. User-defined types without a registered sample are
  -- silently skipped.
  _ <- defaultValueFor' innerTy
  pure (Hole s (ExprHole (NothingExpr innerTy)) "" "" False)
  where
    orElse (Just x) _ = Just x
    orElse Nothing  y = y

-- | Fallback for `matchNothingExpr`: if every local binder typed `Maybe T`
-- in this function agrees on the same concrete `T`, return that `T`.
-- Returns Nothing when there are zero local Maybes or two distinct
-- inner types in scope (which would make a guess unsafe).
uniqueLocalMaybeInner :: Map.Map String Text -> Maybe Text
uniqueLocalMaybeInner localTypes =
  let inners = [ inner
               | t <- Map.elems localTypes
               , Just inner <- [maybeInnerOf t]
               ]
      uniq = uniqueList inners
  in case uniq of
       [t] -> Just t
       _   -> Nothing
  where
    uniqueList = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

-- | Strip a `Maybe ` prefix; return the inner type iff it's
-- concrete (no free type variables).
maybeInnerOf :: Text -> Maybe Text
maybeInnerOf t = case T.stripPrefix "Maybe " t of
  Just rest
    | let inner = T.strip rest
    , not (T.null inner)
    , not (hasFreeVarText inner)
    -> Just inner
  _ -> Nothing

-- | Heuristic: a type expression has a free variable if any
-- whitespace-separated token starts with a lowercase letter (and isn't a
-- keyword). Used by `maybeInnerOf` / `firstMaybeInnerType`.
hasFreeVarText :: Text -> Bool
hasFreeVarText ty = any tokenIsTyVar (T.words ty)
  where
    tokenIsTyVar tok = case T.unpack tok of
      ""        -> False
      (c:_)     -> c >= 'a' && c <= 'z'

-- | Given a stack of ancestor types (innermost first), return the first one
-- that renders as `Maybe T` for some `T` not itself containing a free type
-- variable. Returns just the inner `T`.
firstMaybeInnerType :: [Text] -> Maybe Text
firstMaybeInnerType = go
  where
    go []     = Nothing
    go (t:ts) =
      case T.stripPrefix "Maybe " t of
        Just rest
          | let inner = T.strip rest
          , not (T.null inner)
          , not (hasFreeVar inner)
          -> Just inner
        _ -> go ts

    -- A type expression has a free type variable if any whitespace-separated
    -- token starts with a lowercase letter (and isn't a keyword/type-class).
    -- This is a heuristic but works for the common cases (`Int`, `[Char]`,
    -- `(Int, Bool)`, …).
    hasFreeVar ty = any looksLikeTyVar (T.words ty)
    looksLikeTyVar tok = case T.unpack tok of
      (c:_) | c `elem` ['a'..'z'] -> True
      _                           -> False

-- True if the NodeInfo's identifier list contains a name with the given
-- fully-qualified key (e.g. "GHC.Internal.Maybe.Just").
refersTo :: String -> NodeInfo a -> Bool
refersTo qname ni =
  let qnames =
        [ moduleNameString (moduleName m) ++ "." ++ occNameString (nameOccName nm)
        | (Right nm, _) <- Map.toList (nodeIdentifiers ni)
        , Just m <- [nameModule_maybe nm]
        ]
  in qname `elem` qnames

-- `not <arg>`: HsApp whose function is `GHC.Classes.not`. The rewrite drops
-- the `not` and leaves the argument bare. This flips Boolean polarity at
-- the call site, which is a high-value mutation for branch coverage.
matchNotDrop :: HieAST TypeIndex -> Maybe Hole
matchNotDrop (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsApp" (nodeAnnotations ni))
  case kids of
    [Node sniFn _ _, argNode] -> do
      niFn <- Map.lookup SourceInfo (getSourcedNodeInfo sniFn)
      guard (hasAnnot "HsVar" (nodeAnnotations niFn))
      guard (refersTo "GHC.Classes.not" niFn)
      pure (Hole s (ExprHole (NotDrop (nodeSpan argNode))) "" "" False)
    _ -> Nothing

-- `negate <arg>` (HsApp) or `- <arg>` (NegApp): drop the negation.
-- We match the NegApp variant since `negate <arg>` is structurally a plain
-- HsApp and is well-served by the IdHole machinery already.
matchNegateDrop :: HieAST TypeIndex -> Maybe Hole
matchNegateDrop (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "NegApp" (nodeAnnotations ni))
  case kids of
    [argNode] -> pure (Hole s (ExprHole (NegateDrop (nodeSpan argNode))) "" "" False)
    _         -> Nothing

-- `x + 0`, `x - 0`, `x * 1`: OpApp with the right operand a literal that's
-- the identity for that operator. The rewrite collapses to `x`. This tests
-- whether the surrounding code is robust against arithmetic simplifications
-- the compiler might (or might not) perform.
matchArithIdentity :: ByteString -> HieAST TypeIndex -> Maybe Hole
matchArithIdentity src (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "OpApp" (nodeAnnotations ni))
  case kids of
    [lhs, Node sniOp _ _, rhs] -> do
      niOp <- Map.lookup SourceInfo (getSourcedNodeInfo sniOp)
      let opIs n = refersTo n niOp
          isPlusOrMinus = opIs "GHC.Internal.Num.+" || opIs "GHC.Num.+"
                       || opIs "GHC.Internal.Num.-" || opIs "GHC.Num.-"
          isTimes       = opIs "GHC.Internal.Num.*" || opIs "GHC.Num.*"
          rhsBytes      = literalBytes src rhs
          rhsIsZero     = rhsBytes == Just "0"
          rhsIsOne      = rhsBytes == Just "1"
      guard ((isPlusOrMinus && rhsIsZero) || (isTimes && rhsIsOne))
      pure (Hole s (ExprHole (ArithIdentity (nodeSpan lhs))) "" "" False)
    _ -> Nothing

-- | If the node is an HsOverLit / HsLit, return its source-text bytes.
-- Used by `matchArithIdentity` to recognise the literal `0`/`1` operand.
literalBytes :: ByteString -> HieAST TypeIndex -> Maybe ByteString
literalBytes src (Node sni sp _) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  let anns = nodeAnnotations ni
  guard (hasAnnot "HsOverLit" anns || hasAnnot "HsLit" anns)
  let ByteRange a b = spanToByteRange src sp
  Just (BS.take (b - a) (BS.drop a src))

-- `(a, b)`: ExplicitTuple with exactly two element children, both of which
-- have the SAME type. Swapping a heterogeneous tuple (e.g. `(Int, String)`)
-- would change its type and break the surrounding context; we conservatively
-- only fire for `(T, T)` shapes.
matchTupleSwap :: Array TypeIndex HieTypeFlat -> [Text] -> HieAST TypeIndex -> Maybe Hole
matchTupleSwap tyArr ancestorTys (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "ExplicitTuple" (nodeAnnotations ni))
  case filter isPresentElem kids of
    [a, b] -> do
      -- Try several type sources, in order of trustworthiness:
      -- 1. The ExplicitTuple's own nodeType (often empty in HIE).
      -- 2. The two elements' rendered types via `sameRenderedType`.
      -- 3. The innermost ancestor type whose shape looks like a 2-tuple.
      let own = case nodeType ni of
            (ti:_) -> Just (renderTypeKey (recoverFullType ti tyArr))
            []     -> Nothing
          sameByEl = sameRenderedType tyArr a b
          ancHomo = any isHomogeneousPairType ancestorTys
          isHomo  = (maybe False isHomogeneousPairType own)
                    || sameByEl
                    || ancHomo
      guard isHomo
      pure (Hole s (ExprHole (TupleSwap (nodeSpan a) (nodeSpan b))) "" "" False)
    _      -> Nothing
  where
    isPresentElem (Node sniK _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sniK) of
      Nothing -> False
      Just nk ->
        let anns = nodeAnnotations nk
        in not (Set.null anns)
           -- Exclude evidence/dictionary children that GHC inserts and
           -- which won't appear in the source as tuple elements.
           && not (all isXExpr (Set.toList anns))
    isXExpr (NodeAnnotation cstr _) = unpackFS cstr == "XExpr"

-- | A 2-tuple type is homogeneous when both element types are the same.
-- GHC 9.10's HIE renders 2-tuples both as `(T, T)` (paren form, when the
-- type was specified that way) and as `Tuple2 T T` (canonical form, when
-- inferred). The ancestor type stack may also contain a *function* type
-- like `Int -> Tuple2 Int Int`; we accept that too by stripping the
-- arrow-prefix to look at the result.
isHomogeneousPairType :: Text -> Bool
isHomogeneousPairType key0 =
  let key = T.strip (stripArrowPrefix key0)
  in tryParenForm key || tryTupleNForm key
  where
    -- Walk past any number of `... ->` prefixes to get to the final
    -- result type. We only split on top-level `->`.
    stripArrowPrefix k = case findTopArrow k of
      Just rest -> stripArrowPrefix rest
      Nothing   -> k

    findTopArrow k = goA 0 (T.unpack k)
      where
        goA :: Int -> String -> Maybe Text
        goA _ [] = Nothing
        goA 0 ('-':'>':rest) = Just (T.pack (dropWhile (== ' ') rest))
        goA d ('(':rest) = goA (d+1) rest
        goA d (')':rest) = goA (max 0 (d-1)) rest
        goA d (_:rest)   = goA d rest

    tryParenForm k = case T.uncons k of
      Just ('(', rest) | not (T.null rest) && T.last rest == ')' ->
        let body = T.init rest
        in case splitTopComma body of
             [a, b] -> T.strip a == T.strip b
             _      -> False
      _ -> False

    tryTupleNForm k = case T.words k of
      ("Tuple2":aWords)
        | (a:b:_) <- splitOnSpaceTop (T.unwords aWords)
        -> T.strip a == T.strip b
      _ -> False

-- Top-level (paren-depth 0) split on a space character. For `Tuple2 Int Int`,
-- after removing the `Tuple2` head, we want `["Int", "Int"]`. For
-- `Tuple2 [Int] [Int]` we still want two elements.
splitOnSpaceTop :: Text -> [Text]
splitOnSpaceTop t = go (0 :: Int) [] (T.unpack t)
  where
    go _ acc [] = [T.pack (reverse acc)]
    go 0 acc (' ':rest) = T.pack (reverse acc) : go 0 [] rest
    go d acc ('(':rest) = go (d+1) ('(':acc) rest
    go d acc (')':rest) = go (max 0 (d-1)) (')':acc) rest
    go d acc ('[':rest) = go (d+1) ('[':acc) rest
    go d acc (']':rest) = go (max 0 (d-1)) (']':acc) rest
    go d acc (c:rest)   = go d (c:acc) rest

-- Split text on top-level comma (paren-depth zero).
splitTopComma :: Text -> [Text]
splitTopComma t = go (0 :: Int) [] (T.unpack t)
  where
    go _ acc [] = [T.pack (reverse acc)]
    go 0 acc (',':rest) = T.pack (reverse acc) : go 0 [] rest
    go d acc ('(':rest) = go (d+1) ('(':acc) rest
    go d acc (')':rest) = go (max 0 (d-1)) (')':acc) rest
    go d acc (c:rest)   = go d (c:acc) rest

-- | Compare two AST nodes by their rendered type-keys. We need this rather
-- than TypeIndex equality because GHC's HIE type array stores each type
-- *instance* separately -- two `Int`-typed expressions in the same module
-- may have different TypeIndex values that nonetheless render to the same
-- `Int` string. The rendered key is the canonical equality.
--
-- We consult `nodeType` first; if empty (typical for local HsVars), fall
-- back to the first identifier's `identType` from `nodeIdentifiers`.
sameRenderedType :: Array TypeIndex HieTypeFlat -> HieAST TypeIndex -> HieAST TypeIndex -> Bool
sameRenderedType tyArr = sameRenderedTypeWith tyArr Map.empty

-- | Like `sameRenderedType` but accepts a `localTypes` map. Use this when
-- the comparison may involve HsVar uses whose `identType` is elided by HIE.
sameRenderedTypeWith
  :: Array TypeIndex HieTypeFlat
  -> Map.Map String Text
  -> HieAST TypeIndex
  -> HieAST TypeIndex
  -> Bool
sameRenderedTypeWith tyArr localTypes a b = case (renderedTy a, renderedTy b) of
  (Just ka, Just kb) -> ka == kb
  _                  -> False
  where
    renderedTy (Node sn _ kids') = do
      ni <- Map.lookup SourceInfo (getSourcedNodeInfo sn)
      case nodeType ni of
        (ti:_) -> Just (renderTypeKey (recoverFullType ti tyArr))
        []     -> case [ ti | (_, dets) <- Map.toList (nodeIdentifiers ni)
                            , ti <- maybeToList (identType dets) ] of
                    (ti:_) -> Just (renderTypeKey (recoverFullType ti tyArr))
                    []     ->
                      -- Try the localTypes pre-pass: if any identifier
                      -- name maps to a known type, use it.
                      case [ key
                           | (Right nm, _) <- Map.toList (nodeIdentifiers ni)
                           , Just key <- [Map.lookup (occNameString (nameOccName nm)) localTypes]
                           ] of
                        (k:_) -> Just k
                        []    ->
                          -- Last resort: look at the (only) child's type.
                          case kids' of
                            [Node sn' _ _] -> do
                              ni' <- Map.lookup SourceInfo (getSourcedNodeInfo sn')
                              case nodeType ni' of
                                (ti:_) -> Just (renderTypeKey (recoverFullType ti tyArr))
                                []     -> Nothing
                            _ -> Nothing

-- `[a, b, c]` with ≥2 elements: drop one element. The hole's span covers
-- the entire literal; the rewrite emits a new list with the second-element
-- span removed (a stable, deterministic choice -- we don't randomise which
-- one to drop so the mutation is reproducible per `--seed`).
matchListElementDrop :: HieAST TypeIndex -> Maybe Hole
matchListElementDrop (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "ExplicitList" (nodeAnnotations ni))
  case kids of
    -- Stash the FIRST element's span; the rewrite drops it from the source.
    (k:_:_) -> pure (Hole s (ExprHole (ListElementDrop (nodeSpan k))) "" "" False)
    _       -> Nothing

-- `[a..b]`: ArithSeq node. We nudge the upper bound by +1. (Other variants
-- like `[a..]`, `[a,b..]`, `[a,b..c]` are also ArithSeq; we match only the
-- two-child form for safety.)
matchArithSeqNudge :: HieAST TypeIndex -> Maybe Hole
matchArithSeqNudge (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "ArithSeq" (nodeAnnotations ni))
  case kids of
    [_, upper] -> pure (Hole s (ExprHole (ArithSeqNudge (nodeSpan upper) 1)) "" "" False)
    _          -> Nothing

-- | `\x -> x`: HsLam with a single Match whose VarPat name matches the body
-- HsVar's name. Collapsed to `id`.
matchLambdaToId :: HieAST TypeIndex -> Maybe Hole
matchLambdaToId (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsLam" (nodeAnnotations ni))
  -- A simple `\x -> x` lambda has a Match child with [VarPat, GRHS(HsVar)]
  -- structure. We dig in shallowly enough to confirm the names match.
  let varPats  = [ pn | n <- descendants kids, isAnn "VarPat" n, pn <- patIdents n ]
      uses     = [ un | n <- descendants kids, isAnn "HsVar" n,  un <- localUses n ]
  guard (case (varPats, uses) of
           ([x], [u]) -> x == u
           _          -> False)
  pure (Hole s (ExprHole LambdaToId) "" "" False)
  where
    descendants ns = ns ++ concatMap (descendants . nodeChildren) ns
    isAnn a (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nn -> hasAnnot a (nodeAnnotations nn)
    patIdents (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> []
      Just nn -> [ occNameString (nameOccName nm)
                 | (Right nm, _) <- Map.toList (nodeIdentifiers nn)
                 ]
    localUses (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> []
      Just nn -> [ occNameString (nameOccName nm)
                 | (Right nm, _) <- Map.toList (nodeIdentifiers nn)
                 , Nothing <- [nameModule_maybe nm]
                 ]

-- | `\x -> f x`: HsLam with one VarPat (the binder `x`), whose body is an
-- HsApp whose argument is `x` and whose function is some other identifier
-- `f`. Collapses to `f`.
--
-- Safety: `\x -> f x` is eta-equivalent to `f` when `x` doesn't appear free
-- in `f`. We refuse to fire when `f` and `x` are the same local name (the
-- `\x -> x x` shape, which would emit an unbound `x`). We don't attempt
-- the full free-variables check; `f` being a bare HsVar means it's a
-- single identifier whose binding lives outside the lambda, so its only
-- way to capture `x` would be to literally *be* `x` — which we screen.
matchLambdaEtaReduce :: HieAST TypeIndex -> Maybe Hole
matchLambdaEtaReduce (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsLam" (nodeAnnotations ni))
  let varPats = [ pn | n <- descendants kids, isAnn "VarPat" n, pn <- patIdents n ]
  case varPats of
    [pVar] ->
      case firstEligibleApp pVar (descendants kids) of
        Just funSp -> pure (Hole s (ExprHole (LambdaEtaReduce funSp)) "" "" False)
        Nothing    -> Nothing
    _ -> Nothing
  where
    descendants ns = ns ++ concatMap (descendants . nodeChildren) ns
    isAnn a (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nn -> hasAnnot a (nodeAnnotations nn)
    patIdents (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> []
      Just nn -> [ occNameString (nameOccName nm)
                 | (Right nm, _) <- Map.toList (nodeIdentifiers nn)
                 ]

    firstEligibleApp _ []       = Nothing
    firstEligibleApp pVar (n:ns)
      | isAnn "HsApp" n
      , Just funSp <- parseEtaApp pVar n
      = Just funSp
      | otherwise = firstEligibleApp pVar ns

    parseEtaApp pVar (Node _ _ [fNode, aNode]) = do
      aName <- soleLocalVarName aNode
      guard (aName == pVar)
      (funSp, funName) <- varSpanAndName fNode
      guard (funName /= pVar)
      Just funSp
    parseEtaApp _ _ = Nothing

    soleLocalVarName (Node sn _ _) = do
      nn <- Map.lookup SourceInfo (getSourcedNodeInfo sn)
      guard (hasAnnot "HsVar" (nodeAnnotations nn))
      case [ occNameString (nameOccName nm)
           | (Right nm, _) <- Map.toList (nodeIdentifiers nn)
           , Nothing <- [nameModule_maybe nm]
           ] of
        (n:_) -> Just n
        _     -> Nothing

    varSpanAndName (Node sn sp _) = do
      nn <- Map.lookup SourceInfo (getSourcedNodeInfo sn)
      guard (hasAnnot "HsVar" (nodeAnnotations nn))
      case [ occNameString (nameOccName nm)
           | (Right nm, _) <- Map.toList (nodeIdentifiers nn)
           ] of
        (n:_) -> Just (sp, n)
        _     -> Nothing

-- | `let x = e in body`: HsLet with a single FunBind/PatBind binding a name
-- `x` to RHS `e`, where `x` appears exactly once in `body`. Collapses to
-- `body` with `x` replaced by `(e)`.
--
-- Safety: substituting the bound expression at every use site preserves
-- types (we keep the parens to defend against precedence shifts). The
-- single-use requirement preserves sharing — repeated inlining of a
-- multi-use binding could change asymptotics but stays type-safe.
matchLetInline :: ByteString -> HieAST TypeIndex -> Maybe Hole
matchLetInline _src (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsLet" (nodeAnnotations ni))
  -- Top-level HsLet children: a HsValBinds wrapper (or FunBind directly)
  -- plus the body expression. Find both.
  let bindingNodes = [ n | n <- kids, isBindingOrWrapper n ]
      bodyNodes    = [ n | n <- kids, not (isBindingOrWrapper n)
                                     , not (hasEmptyAnnots n) || hasExprAnnot n ]
  case (concatMap unwrapBindings bindingNodes, bodyNodes) of
    ([bind], [body]) -> do
      (bindName, rhsSp) <- extractSimpleBinding bind
      let useSpans = [ nodeSpan n
                     | n <- descendants [body]
                     , isAnn "HsVar" n
                     , Just nm <- [soleLocalName n]
                     , nm == bindName
                     ]
      case useSpans of
        [_] -> pure (Hole s
                       (ExprHole (LetInline rhsSp useSpans (nodeSpan body)))
                       "" "" False)
        _ -> Nothing
    _ -> Nothing
  where
    descendants ns = ns ++ concatMap (descendants . nodeChildren) ns
    isAnn a (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nn -> hasAnnot a (nodeAnnotations nn)

    -- A binding child is either a FunBind / PatBind directly, or a wrapper
    -- (HsValBinds / XValBindsLR) that contains them.
    isBindingOrWrapper n = isAnn "FunBind" n || isAnn "PatBind" n
                        || isAnn "HsValBinds" n || isAnn "XValBindsLR" n

    unwrapBindings n@(Node _ _ ckids)
      | isAnn "FunBind" n || isAnn "PatBind" n = [n]
      | otherwise = concatMap unwrapBindings ckids

    hasEmptyAnnots (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> True
      Just nn -> Set.null (nodeAnnotations nn)

    hasExprAnnot (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nn -> any ((":HsExpr" `isPrefixOf`) . dropTilColon) $
                   [ unpackFS t | NodeAnnotation _ t <- Set.toList (nodeAnnotations nn) ]
        where dropTilColon = dropWhile (/= ':')

    -- Pull out (name, rhs-span) from a FunBind whose Match has a single
    -- GRHS body. The GRHS *includes* its leading `=`, so we descend one
    -- level to the GRHS's child expression and take that span instead.
    extractSimpleBinding (Node _ _ bkids) =
      case [ pn | n <- bkids, hasEmptyAnnots n
                            , (Right nm, _) <- nodeIdsOf n
                            , Nothing <- [nameModule_maybe nm]
                            , let pn = occNameString (nameOccName nm) ] of
        (nm:_) -> case [ nodeSpan c
                       | g <- descendants bkids
                       , isAnn "GRHS" g
                       , c <- nodeChildren g
                       ] of
          (rhsSp:_) -> Just (nm, rhsSp)
          _ -> Nothing
        _ -> Nothing

    nodeIdsOf (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> []
      Just nn -> Map.toList (nodeIdentifiers nn)

    soleLocalName (Node sn _ _) = do
      nn <- Map.lookup SourceInfo (getSourcedNodeInfo sn)
      guard (hasAnnot "HsVar" (nodeAnnotations nn))
      case [ occNameString (nameOccName nm)
           | (Right nm, _) <- Map.toList (nodeIdentifiers nn)
           , Nothing <- [nameModule_maybe nm]
           ] of
        (n:_) -> Just n
        _     -> Nothing

-- | `case Just <arg> of Just x -> <body>; _ -> _`: collapses to
-- `let x = <arg> in <body>`. Only fires for the `Maybe.Just` shape today;
-- extending to `Either.Right`, tuples, etc. is mechanical but each adds
-- its own matching to the scrutinee + arm pair.
matchCaseKnownCon :: HieAST TypeIndex -> Maybe Hole
matchCaseKnownCon (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsCase" (nodeAnnotations ni))
  case kids of
    (scrutNode:rest) -> do
      argSp <- scrutineeJustArg scrutNode
      armBody <- firstJustArmBody rest
      let (varNameSp, bodySp) = armBody
      pure (Hole s
              (ExprHole (CaseKnownConCollapse [(argSp, varNameSp)] bodySp))
              "" "" False)
    _ -> Nothing
  where
    descendants ns = ns ++ concatMap (descendants . nodeChildren) ns
    isAnn a (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nn -> hasAnnot a (nodeAnnotations nn)

    -- Pull `<arg>` out of `Just <arg>`. The HsApp's left child is HsVar Just.
    scrutineeJustArg (Node sn _ ckids) = do
      nn <- Map.lookup SourceInfo (getSourcedNodeInfo sn)
      guard (hasAnnot "HsApp" (nodeAnnotations nn))
      case ckids of
        [Node sf _ _, Node _ argSp _] -> do
          nf <- Map.lookup SourceInfo (getSourcedNodeInfo sf)
          guard (hasAnnot "HsVar" (nodeAnnotations nf))
          guard (refersTo "GHC.Internal.Maybe.Just" nf
                  || refersTo "Data.Maybe.Just" nf)
          Just argSp
        _ -> Nothing

    -- Find the arm whose pattern is `Just <VarPat>`; return its variable
    -- name span and body span. We descend through the case scaffolding to
    -- find Match nodes.
    firstJustArmBody nodes = listToMaybe
      [ (varSp, bodySp)
      | match <- descendants nodes
      , isAnn "Match" match
      , let mKids = nodeChildren match
      , Just (varSp) <- [matchJustPattern mKids]
      , Just bodySp  <- [matchGrhsBody mKids]
      ]

    listToMaybe (x:_) = Just x
    listToMaybe []    = Nothing

    matchJustPattern mKids = listToMaybe
      [ varSp
      | p <- mKids
      , isAnn "ConPat" p
      , let pKids = nodeChildren p
      , [conNode, varNode] <- [pKids]
      , conPointsAt "GHC.Internal.Maybe.Just" conNode
        || conPointsAt "Data.Maybe.Just" conNode
      , isAnn "VarPat" varNode
      , let Node _ varSp _ = varNode
      ]

    conPointsAt qname (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nn -> refersTo qname nn

    matchGrhsBody mKids = listToMaybe
      [ bSp
      | g <- mKids
      , isAnn "GRHS" g
      , let gKids = nodeChildren g
      , (bSp:_) <- [map nodeSpan gKids]
      ]

-- | `fromIntegral <arg>`: HsApp whose function is `fromIntegral`.
--
-- We only fire when the conversion is a no-op: the argument's type
-- matches the result type that this expression is expected to produce.
-- HIE rarely records nodeType on HsApp nodes directly, so we recover
-- the expected type from the ancestor stack (the immediately enclosing
-- function type's result position).
--
-- For `roundtrip :: Int -> Int; roundtrip n = fromIntegral n`:
--   * arg `n` has type `Int` (from localTypes)
--   * the result position of `Int -> Int` is `Int`
--   * match -> fire; dropping preserves typechecking
--
-- For `widen :: Int -> Integer; widen n = fromIntegral n`:
--   * arg `n` has type `Int`
--   * the result position of `Int -> Integer` is `Integer`
--   * no match -> don't fire; we never produce a broken mutation
matchFromIntegralDrop
  :: Array TypeIndex HieTypeFlat
  -> Map.Map String Text
  -> [Text]
  -> HieAST TypeIndex
  -> Maybe Hole
matchFromIntegralDrop tyArr localTypes ancestorTys (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsApp" (nodeAnnotations ni))
  case kids of
    [Node sniFn _ _, argNode] -> do
      niFn <- Map.lookup SourceInfo (getSourcedNodeInfo sniFn)
      guard (hasAnnot "HsVar" (nodeAnnotations niFn))
      guard (refersTo "GHC.Internal.Real.fromIntegral" niFn
              || refersTo "GHC.Real.fromIntegral" niFn)
      argTy <- nodeRenderedType tyArr localTypes argNode
      let resultTys = mapMaybe arrowResult ancestorTys
      guard (argTy `elem` resultTys)
      pure (Hole s (ExprHole (FromIntegralDrop (nodeSpan argNode))) "" "" False)
    _ -> Nothing

-- | Render a node's type by trying nodeType, then identType, then
-- localTypes (by name) -- the same chain `sameRenderedTypeWith` uses.
nodeRenderedType
  :: Array TypeIndex HieTypeFlat
  -> Map.Map String Text
  -> HieAST TypeIndex
  -> Maybe Text
nodeRenderedType tyArr localTypes (Node sn _ _) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sn)
  case nodeType ni of
    (ti:_) -> Just (renderTypeKey (recoverFullType ti tyArr))
    []     -> case [ ti | (_, dets) <- Map.toList (nodeIdentifiers ni)
                        , ti <- maybeToList (identType dets) ] of
                (ti:_) -> Just (renderTypeKey (recoverFullType ti tyArr))
                []     -> case [ key
                               | (Right nm, _) <- Map.toList (nodeIdentifiers ni)
                               , Just key <- [Map.lookup
                                              (occNameString (nameOccName nm))
                                              localTypes]
                               ] of
                            (k:_) -> Just k
                            []    -> Nothing

-- | For a function type like `Int -> Bool -> String`, return `String`
-- (the rightmost result). For a non-function type, return it unchanged.
arrowResult :: Text -> Maybe Text
arrowResult t =
  let stripped = T.strip t
      go acc = case T.breakOn " -> " acc of
        (lhs, rest) | T.null rest -> lhs
                    | otherwise   -> go (T.drop 4 rest)
  in Just (T.strip (go stripped))

-- | `seq <a> <b>`: HsApp wrapping HsApp wrapping `seq`. We match the
-- outer HsApp where the recursive function is the inner HsApp(seq, a)
-- and the outer argument is b. Drop the whole thing to just b.
matchSeqDrop :: HieAST TypeIndex -> Maybe Hole
matchSeqDrop (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsApp" (nodeAnnotations ni))
  case kids of
    [Node sniInner _ innerKids, bArg] -> do
      niInner <- Map.lookup SourceInfo (getSourcedNodeInfo sniInner)
      guard (hasAnnot "HsApp" (nodeAnnotations niInner))
      case innerKids of
        [Node sniFn _ _, _aArg] -> do
          niFn <- Map.lookup SourceInfo (getSourcedNodeInfo sniFn)
          guard (hasAnnot "HsVar" (nodeAnnotations niFn))
          guard (refersTo "GHC.Internal.Prim.seq" niFn
                  || refersTo "GHC.Prim.seq" niFn
                  || refersTo "GHC.Internal.Base.seq" niFn)
          pure (Hole s (ExprHole (SeqDrop (nodeSpan bArg))) "" "" False)
        _ -> Nothing
    _ -> Nothing

-- | `!x` BangPat: drop the bang. The HIE node has annotation `BangPat`
-- and a single VarPat (or other Pat) child. Hole span is the BangPat's
-- node span; the rewrite emits the child's bytes (which omits the `!`).
matchBangDrop :: HieAST TypeIndex -> Maybe Hole
matchBangDrop (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "BangPat" (nodeAnnotations ni))
  case kids of
    [innerNode] -> pure (Hole s (ExprHole (BangDrop (nodeSpan innerNode))) "" "" False)
    _           -> Nothing

-- | `r { fA = x, fB = y }`: RecordUpd with ≥2 field-update children of
-- the same type. Swap the two update expressions. We compare type indices
-- on the value-children to be sure types match.
matchRecordFieldSwap
  :: Array TypeIndex HieTypeFlat
  -> Map.Map String Text
  -> HieAST TypeIndex
  -> Maybe Hole
matchRecordFieldSwap tyArr localTypes (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "RecordUpd" (nodeAnnotations ni)
          || hasAnnot "RecordCon" (nodeAnnotations ni))
  let fieldNodes  = filter isFieldNode kids
      fieldValues = [ valNode | fn <- fieldNodes
                              , Just valNode <- [fieldValueNode fn] ]
  -- Find the first PAIR of fields whose values render to the same type.
  case [ (nodeSpan va, nodeSpan vb)
       | va:rest <- tails' fieldValues
       , vb      <- rest
       , sameRenderedTypeWith tyArr localTypes va vb
       ] of
    ((aSp, bSp):_) ->
      pure (Hole s (ExprHole (RecordFieldSwap aSp bSp)) "" "" False)
    [] -> Nothing
  where
    isFieldNode (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nf -> let a = nodeAnnotations nf
                 in hasAnnot "HsFieldBind" a
                    || hasAnnot "HsRecField" a
                    || hasAnnot "HsRecUpdField" a

    fieldValueNode (Node _ _ fkids) = case reverse fkids of
      (valNode:_) -> Just valNode
      []          -> Nothing

    tails' xs@(_:rest) = xs : tails' rest
    tails' []          = []

-- | HsCase with ≥2 Match children: swap the first two arms.
matchCaseArmSwap :: HieAST TypeIndex -> Maybe Hole
matchCaseArmSwap (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsCase" (nodeAnnotations ni))
  -- Children: scrutinee + Match... The Match children are the arms.
  let arms = filter isMatch kids
  case arms of
    (a:b:_) -> pure (Hole s (ExprHole (CaseArmSwap (nodeSpan a) (nodeSpan b))) "" "" False)
    _       -> Nothing
  where
    isMatch (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nn -> hasAnnot "Match" (nodeAnnotations nn)

-- | `a >> b` (or `a *> b`): OpApp whose operator HsVar is `>>` or `*>`.
-- Drop the first action; keep just `b`. Same type as the original since
-- `>>` is `m _ -> m b -> m b`.
matchAndThenDrop :: HieAST TypeIndex -> Maybe Hole
matchAndThenDrop (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "OpApp" (nodeAnnotations ni))
  case kids of
    [_lhs, Node sniOp _ _, rhs] -> do
      niOp <- Map.lookup SourceInfo (getSourcedNodeInfo sniOp)
      let opIs n = refersTo n niOp
      guard (opIs "GHC.Internal.Base.>>" || opIs "GHC.Base.>>"
              || opIs "GHC.Internal.Base.*>" || opIs "GHC.Base.*>"
              || opIs "Control.Applicative.*>")
      pure (Hole s (ExprHole (AndThenDrop (nodeSpan rhs))) "" "" False)
    _ -> Nothing

-- | `do { s1; s2; ...; sN }`: drop a non-last `BodyStmt`. Skipping a
-- BindStmt could break a later reference to its binder; skipping the
-- last statement would change the do-block's return type. Both are
-- avoided.
--
-- HIE wraps a do-block's statements in an empty-annotation child node
-- (`(15:3-17:12 []  ...)`), so we descend one level into the wrapper
-- before enumerating the statements.
matchDoStmtDrop :: HieAST TypeIndex -> Maybe Hole
matchDoStmtDrop (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsDo" (nodeAnnotations ni))
  let stmtKids = case findWrapper kids of
        Just (Node _ _ wkids) -> wkids
        Nothing               -> kids
      stmts = filter isStmtNode stmtKids
  -- Find the first BodyStmt that isn't the last statement.
  let candidates =
        [ st
        | (i, st) <- zip [0 :: Int ..] stmts
        , i < length stmts - 1
        , isBodyStmt st
        ]
  case candidates of
    (st:_) -> pure (Hole s (ExprHole (DoStmtDrop s (nodeSpan st))) "" "" False)
    []     -> Nothing
  where
    isStmtNode (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nn -> let a = nodeAnnotations nn
                 in hasAnnot "BodyStmt" a
                    || hasAnnot "BindStmt" a
                    || hasAnnot "LetStmt"  a
                    || hasAnnot "LastStmt" a

    isBodyStmt (Node sn _ _) = case Map.lookup SourceInfo (getSourcedNodeInfo sn) of
      Nothing -> False
      Just nn -> hasAnnot "BodyStmt" (nodeAnnotations nn)
                 && not (hasAnnot "BindStmt" (nodeAnnotations nn))
                 && not (hasAnnot "LetStmt"  (nodeAnnotations nn))

    -- The do-block's statements live under an empty-annotation wrapper
    -- child in HIE. Find the first kid whose own source-info has zero
    -- annotations.
    findWrapper [] = Nothing
    findWrapper (k@(Node sni' _ _):rest) =
      case Map.lookup SourceInfo (getSourcedNodeInfo sni') of
        Just ni' | Set.null (nodeAnnotations ni') -> Just k
        _                                          -> findWrapper rest

-- | `mapM_ f xs` / `forM_ xs f` / `traverse_ f xs` / `for_ xs f` /
-- `sequence_ xs` -> `pure ()`.
--
-- Match only the OUTERMOST HsApp of the full-arity call. The inner
-- chain levels (e.g. `mapM_ f`, partial application) must NOT fire --
-- otherwise the rewrite produces `pure () xs` which doesn't typecheck.
-- We achieve this by requiring chain depth == function arity.
matchActionDrop :: HieAST TypeIndex -> Maybe Hole
matchActionDrop n@(Node sni s _) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsApp" (nodeAnnotations ni))
  (qname, depth) <- chainHeadAndDepth n
  arity <- Map.lookup qname iterationActionArity
  guard (depth == arity)
  pure (Hole s (ExprHole ActionDrop) "" "" False)

-- | Name -> argument count for the iteration-effect functions we
-- recognise. The walker only fires `ActionDrop` when an HsApp chain's
-- depth equals the function's arity, ensuring full-arity application.
iterationActionArity :: Map.Map String Int
iterationActionArity = Map.fromList
  [ ("GHC.Internal.Data.Foldable.mapM_",     2)
  , ("Control.Monad.mapM_",                  2)
  , ("Data.Foldable.mapM_",                  2)
  , ("GHC.Internal.Data.Foldable.traverse_", 2)
  , ("Data.Foldable.traverse_",              2)
  , ("Control.Monad.forM_",                  2)
  , ("Data.Foldable.for_",                   2)
  , ("GHC.Internal.Data.Foldable.sequence_", 1)
  , ("Data.Foldable.sequence_",              1)
  , ("Control.Monad.sequence_",              1)
  ]

-- | Walk the HsApp chain leftward, returning (function-qname, chain-depth)
-- where depth is the number of HsApp nodes traversed (i.e., the number
-- of arguments applied at this node).
chainHeadAndDepth :: HieAST TypeIndex -> Maybe (String, Int)
chainHeadAndDepth = go 0
  where
    go d (Node sni' _ kids) = case Map.lookup SourceInfo (getSourcedNodeInfo sni') of
      Nothing -> Nothing
      Just ni'
        | hasAnnot "HsApp" (nodeAnnotations ni') -> case kids of
            (h:_) -> go (d + 1) h
            _     -> Nothing
        | hasAnnot "HsVar" (nodeAnnotations ni') -> case
            [ mn ++ "." ++ occ
            | (Right nm, _) <- Map.toList (nodeIdentifiers ni')
            , Just m <- [nameModule_maybe nm]
            , let mn  = moduleNameString (moduleName m)
            , let occ = occNameString (nameOccName nm)
            ] of
              (q:_) -> Just (q, d)
              []    -> Nothing
        | otherwise -> Nothing

-- | Recognize the `HsPar (NegApp (HsLit | HsOverLit))` shape that GHC
-- produces for a parenthesized negative literal like `(-10)`. When matched,
-- emit a single LitHole whose span covers the entire `(...)` -- the splice
-- then replaces the wrapper outright, instead of just the digits inside.
classifyParenNegLit
  :: Array TypeIndex HieTypeFlat
  -> HieAST TypeIndex
  -> Maybe Hole
classifyParenNegLit tyArr (Node sni s kids) = do
  ni <- Map.lookup SourceInfo (getSourcedNodeInfo sni)
  guard (hasAnnot "HsPar" (nodeAnnotations ni))
  case kids of
    [Node sniNeg _ kidsNeg] -> do
      niNeg <- Map.lookup SourceInfo (getSourcedNodeInfo sniNeg)
      guard (hasAnnot "NegApp" (nodeAnnotations niNeg))
      case kidsNeg of
        [Node sniLit _ _] -> do
          niLit <- Map.lookup SourceInfo (getSourcedNodeInfo sniLit)
          guard (isLit (nodeAnnotations niLit))
          ti <- lastMaybe (nodeType niLit)
          let key = renderTypeKey (recoverFullType ti tyArr)
          pure (Hole s LitHole key "" False)
        _ -> Nothing
    _ -> Nothing

isLit :: Set NodeAnnotation -> Bool
isLit anns = hasAnnot "HsLit" anns || hasAnnot "HsOverLit" anns

isVarExpr :: Set NodeAnnotation -> Bool
isVarExpr anns = hasAnnot "HsVar" anns

externalIdent
  :: Set String
  -> NodeInfo TypeIndex
  -> Maybe (String, String)
externalIdent importSet ni =
  let candidates =
        [ (mn, occ)
        | (Right n, _) <- Map.toList (nodeIdentifiers ni)
        , Just m <- [nameModule_maybe n]
        , let mn  = moduleNameString (moduleName m)
        , let occ = occNameString (nameOccName n)
        , inScope mn importSet
        ]
  in lastMaybe candidates

-- | Permissive: a Name is "in scope" if its home module is in the import set
-- directly, or — when ANY recognised re-exporter (Prelude, Data.List,
-- Protolude, …) is imported — its home module is somewhere in the
-- GHC.Internal.* tree. Names in HIE files almost always carry the
-- *original-defining* module (e.g. `GHC.Internal.Data.OldList.sort`),
-- even when the user reaches them through a re-exporter.
--
-- With `NoImplicitPrelude`, Prelude alone isn't a sufficient trigger --
-- the user may be reaching base names through `Data.List` and friends.
-- `unqualifiedImports` populates the import set with the alt-Prelude's
-- transitive reexport list when one is detected, so checking any of those
-- modules here gives the right answer.
inScope :: String -> Set String -> Bool
inScope mn importSet =
  Set.member mn importSet
  || ("GHC.Internal." `isPrefixOf` mn && any (`Set.member` importSet) ghcInternalTriggers)
  where
    ghcInternalTriggers =
      [ "Prelude"
      , "Data.List", "Data.Maybe", "Data.Either", "Data.Tuple"
      , "Data.Bool", "Data.Char", "Data.Eq", "Data.Ord"
      , "Data.Function", "Data.Functor", "Data.Foldable", "Data.Traversable"
      , "Control.Monad", "Control.Applicative"
      , "GHC.List", "GHC.Num", "GHC.Real", "GHC.Show", "GHC.Read"
      , "GHC.Enum", "GHC.Base", "GHC.Classes", "GHC.Types", "GHC.Tuple"
      , "Protolude", "Prelude.Compat", "Relude", "ClassyPrelude"
      , "Universum", "RIO"
      ]

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe xs = Just (last xs)

