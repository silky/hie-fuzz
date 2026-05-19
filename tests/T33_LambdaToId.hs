module T33_LambdaToId where
-- TARGET: identityFn
-- DIMENSION: LambdaToId ExprPattern - `\x -> x` collapses to `id`
--
-- The body uses `\x -> x` directly in a higher-order position. Walker
-- matches the HsLam with single VarPat + matching HsVar use; rewrite is `id`.
--
-- EXPECT: identityFn xs = map id xs
-- EXPECT_MUTATIONS: 1

identityFn :: [Int] -> [Int]
identityFn xs = map (\x -> x) xs
