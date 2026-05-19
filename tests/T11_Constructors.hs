module T11_Constructors where
-- TARGET: judge
-- DIMENSION: data constructors in *expression* position
--
-- Companion to T08: T08's `LT`/`EQ`/`GT` sit in pattern position and the
-- walker correctly leaves them alone. This fixture puts `LT`/`EQ`/`GT`
-- on the RHS of `->` instead, so they show up as `HsVar:HsExpr` nodes
-- pointing at data constructors. The classifier should treat them as
-- IdHoles and Hoogle should offer same-type peers from the Ordering set.
--
-- Mutation surface:
--   LitHoles (Int): 0
--   IdHoles (constructors): LT, EQ, GT
--   IdHoles (Prelude): (>), (==)
--
-- EXPECT_MUTATIONS asserts that across the sweep we observe at least 3
-- distinct mutations -- which proves the constructor swaps + the
-- comparison-operator swaps both fire.
--
-- EXPECT_MUTATIONS: 3

judge :: Int -> Ordering
judge n
  | n > 0     = GT
  | n == 0    = EQ
  | otherwise = LT
