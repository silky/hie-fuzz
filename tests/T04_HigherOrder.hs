module T04_HigherOrder where
-- TARGET: stats
-- DIMENSION: higher-order functions (folds, zips, scans)
--
-- Mutation surface:
--   LitHoles (Int): 0, 1
--   IdHoles (Prelude):
--     foldr, foldl, sum, zipWith, length, filter, even, odd, maximum,
--     scanl, (+), (-), (*)
--
-- Expected outcomes over a sweep:
--   - foldr <-> foldl  (same type once you ignore strictness annotations).
--   - even <-> odd, scanl <-> scanr.
--   - Operators inside (+), (*), (-) as the fold step should swap.

stats :: [Int] -> [Int] -> Int
stats xs ys =
  foldr (+) 0 xs
    + foldl (*) 1 ys
    + sum (zipWith (-) xs ys)
    + length (filter even xs)
    + length (filter odd ys)
    + maximum (scanl (+) 0 xs)
