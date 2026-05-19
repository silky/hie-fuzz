module T32_ScalarVarReplacement where
-- TARGET: pickOne
-- DIMENSION: SVR - swap a locally-bound variable for another of the same type
--
-- The body uses `a + b * c` where all three are `Int`. The walker emits a
-- `LocalIdHole` at each use, listing the OTHER two as peers. Mutations
-- swap `a` -> `b`, `b` -> `c`, etc., giving 6 distinct same-shape outputs.
--
-- EXPECT_MUTATIONS: 3

pickOne :: Int -> Int -> Int -> Int
pickOne a b c = a + b * c
