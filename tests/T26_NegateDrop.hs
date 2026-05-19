module T26_NegateDrop where
-- TARGET: flip
-- DIMENSION: NegateDrop ExprPattern - drops `-` from `-x`
--
-- The body computes `-(n + 1)`. The walker matches the NegApp node and
-- emits an `ExprHole (NegateDrop arg)`; rewrite drops the negation.
--
-- EXPECT_MUTATIONS: 1

flip :: Int -> Int
flip n = -(n + 1)
