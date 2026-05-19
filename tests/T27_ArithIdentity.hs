module T27_ArithIdentity where
-- TARGET: scale
-- DIMENSION: ArithIdentity ExprPattern - collapses `x + 0`, `x * 1`, etc.
--
-- Three identity ops: `n + 0`, `n - 0`, `n * 1`. Each is collapsible.
--
-- EXPECT: scale n = n + (n - 0) * (n * 1)
-- EXPECT_MUTATIONS: 2

scale :: Int -> Int
scale n = (n + 0) + (n - 0) * (n * 1)
