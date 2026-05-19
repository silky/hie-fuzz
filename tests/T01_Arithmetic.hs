module T01_Arithmetic where
-- TARGET: hot
-- DIMENSION: arithmetic density (Num / Integral operators + Int literals)
--
-- Mutation surface:
--   LitHoles (Int): 0, 1, 2, 3, 4, 5, 6, 7, 8, 9
--   IdHoles (Prelude): (+) (-) (*) div mod abs max min succ pred
--
-- Expected outcomes over a sweep:
--   - Every literal should produce at least one mutation across runs.
--   - Each operator/function should produce at least one same-class swap
--     (e.g. (+) -> (-), max -> min, succ -> pred).

hot :: Int -> Int
hot n =
  let a = (n + 1) * 2 - 3
      b = a `mod` 4 + abs (n - 5)
      c = max a (min b 6)
      d = succ c + pred (n + 0)
  in d + 7 `div` (a + 8) - 9
