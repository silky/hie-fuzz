module T05_WhereHeavy where
-- TARGET: process
-- DIMENSION: walker must descend into `where` bindings
--
-- The function span returned by `findFunctionSpan` must cover the whole
-- equation including its `where` clause. If it doesn't, only the holes in
-- the head expression (`total + bonus + penalty`) would be found and the
-- five local bindings below would be invisible.
--
-- Mutation surface (across body + all locals):
--   LitHoles (Int): 0, 1, 2, 5, 10
--   IdHoles (Prelude):
--     sum, map, null, head, length, filter, (+), (-), (*), (<)
--
-- Expected outcomes over a sweep:
--   - At least one mutation should land inside each local: `total`, `bonus`,
--     `penalty`, `double`, `negative`. If mutations only ever land in the
--     head expression, the `where`-walking is broken.

process :: [Int] -> Int
process xs = total + bonus + penalty
  where
    total      = sum (map double xs)
    bonus      = if null xs then 0 else head xs * 10
    penalty    = length (filter negative xs) * 5
    double n   = n * 2 + 1
    negative x = x < 0
