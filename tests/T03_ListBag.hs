module T03_ListBag where
-- TARGET: summarize
-- DIMENSION: list-combinator density (Prelude list surface)
--
-- Mutation surface:
--   LitHoles (Int): 0, 1, 2, 3, 4, 5
--   IdHoles (Prelude):
--     sum, take, reverse, filter, map, length, drop, product, init, tail,
--     maximum, minimum, head, replicate, negate, (:), (>), (*), (+)
--
-- Expected outcomes over a sweep:
--   - take <-> drop, head <-> last, init <-> tail, reverse / sort swaps.
--   - sum <-> product, maximum <-> minimum.
--   - filter section (> 0) should swap to other `Int -> Bool` candidates.

summarize :: [Int] -> Int
summarize xs =
  sum (take 5 (reverse (filter (> 0) (map (* 2) xs))))
    + length (drop 3 xs)
    + product (init (tail (1 : xs)))
    + maximum (0 : map negate xs)
    + minimum (replicate 4 (head xs))
