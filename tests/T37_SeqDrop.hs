module T37_SeqDrop where
-- TARGET: strict
-- DIMENSION: SeqDrop ExprPattern - drop a `seq` annotation
--
-- The body forces `n` with `seq` before returning a computation. The
-- walker matches the (HsApp (HsApp seq n) (n + 1)) shape and emits a
-- SeqDrop hole whose rewrite is the value-arg span.
--
-- EXPECT: strict n = n + 1
-- EXPECT_MUTATIONS: 1

strict :: Int -> Int
strict n = seq n (n + 1)
