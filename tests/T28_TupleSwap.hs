module T28_TupleSwap where
-- TARGET: pair
-- DIMENSION: TupleSwap ExprPattern - swaps `(a, b)` to `(b, a)`
--
-- Body builds `(n, n + 1)`. Walker matches the ExplicitTuple and emits a
-- swap. The rewrite is `(n + 1, n)`.
--
-- EXPECT: pair n = (n + 1, n)
-- EXPECT_MUTATIONS: 1

pair :: Int -> (Int, Int)
pair n = (n, n + 1)
