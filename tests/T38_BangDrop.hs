{-# LANGUAGE BangPatterns #-}
module T38_BangDrop where
-- TARGET: forceMe
-- DIMENSION: BangDrop ExprPattern - drop the `!` from a bang-pattern binder
--
-- `forceMe !n = n + 1` binds `n` strictly. The walker matches the BangPat
-- node and emits a BangDrop. The rewrite emits the inner pattern bytes
-- (just `n`), producing `forceMe n = n + 1`.
--
-- EXPECT: forceMe n = n + 1
-- EXPECT_MUTATIONS: 1

forceMe :: Int -> Int
forceMe !n = n + 1
