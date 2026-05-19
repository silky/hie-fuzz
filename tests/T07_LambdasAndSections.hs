module T07_LambdasAndSections where
-- TARGET: transform
-- DIMENSION: lambda bodies + operator sections
--
-- Each section (`(> 5)`, `(/= 0)`, `(+ 7)`, `(< 100)`, `(== 0)`) and each
-- lambda body (`\x -> x * 2 + 1`) should expose its own holes. Many tools
-- in the wild treat sections as opaque and miss the inner operator — this
-- fixture is designed to surface that bug if it exists.
--
-- Mutation surface:
--   LitHoles (Int): 0, 1, 2, 3, 5, 7, 100
--   IdHoles (Prelude):
--     sum, map, length, filter, product, subtract, takeWhile, dropWhile,
--     (+), (*), (>), (/=), (<), (==)
--
-- Expected outcomes over a sweep:
--   - The constants inside the lambda body (`* 2`, `+ 1`) should swap.
--   - The operators inside each section should swap (e.g. (> 5) -> (< 5)).
--   - Whole HOFs should swap (map <-> filter? -- type-incompatible, so no;
--     takeWhile <-> dropWhile -- yes).

transform :: [Int] -> Int
transform xs =
  sum (map (\x -> x * 2 + 1) xs)
    + length (filter (> 5) xs)
    + sum (map (subtract 3) xs)
    + product (filter (/= 0) (map (+ 7) xs))
    + length (takeWhile (< 100) (dropWhile (== 0) xs))
