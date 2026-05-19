module T25_NotDrop where
-- TARGET: classify
-- DIMENSION: NotDrop ExprPattern - drops `not` from `not x`
--
-- The body contains `not (n > 0)`. The walker matches the HsApp whose
-- function is `GHC.Classes.not` and emits an `ExprHole (NotDrop arg)`.
-- The rewrite replaces `not (n > 0)` with `n > 0`, flipping branch polarity.
--
-- EXPECT: classify n = if (n > 0)
-- EXPECT_MUTATIONS: 1

classify :: Int -> String
classify n = if not (n > 0) then "small" else "big"
