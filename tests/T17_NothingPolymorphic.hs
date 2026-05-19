module T17_NothingPolymorphic where
-- TARGET: makeBox
-- DIMENSION: TcM-driven inference for a `Nothing` position where the
-- enclosing context is `Box a` (not `Maybe a`).
--
-- The HIE ancestor walk in `matchNothingExpr` searches ancestor type
-- strings for the prefix `Maybe `. Here the immediate parent's type is
-- `Box Int`, not `Maybe Int`, so the walk bails. Phase 2 of the
-- limitations plan reads the typechecker's solved type at the same
-- source span (via TcGblEnv) and recovers `Maybe Int`, so the
-- expression-level `Nothing -> Just 0` rewrite now fires.
--
-- EXPECT_MUTATIONS: 1
-- EXPECT: makeBox = Box (Just 0)
-- FORBID: undefined

data Box a = Box (Maybe a)

makeBox :: Box Int
makeBox = Box Nothing
