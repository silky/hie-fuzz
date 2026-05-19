module T08_CaseAndIf where
-- TARGET: categorize
-- DIMENSION: case alternatives, nested case, if/then/else, constructors
--
-- Exercises holes inside case-alternative RHSs and nested case scrutinees.
--
-- Note: `LT`/`EQ`/`GT` and the literal `0` / `2` *as patterns* on the LHS
-- of `->` are pattern nodes (ConPat / LitPat), not expression nodes. The
-- walker only classifies expression-position holes, so these patterns are
-- correctly skipped: mutating a pattern would silently change which case
-- branches fire, which is much riskier than swapping an expression. See
-- T11_Constructors for expression-position constructor mutation.
--
-- Mutation surface:
--   LitHoles (Int):    0, 2, 10, 99, 100        (scrutinees, not patterns)
--   LitHoles (String): "very neg", "neg", "zero", "big even", "even",
--                      "big odd", "odd"          (case-alt RHS expressions)
--   IdHoles (Prelude): compare, (<), (>), mod
--
-- Expected outcomes over a sweep:
--   - Mutations should land in every RHS branch.
--   - `compare` may not swap -- Hoogle alternatives for
--     (Ord a => a -> a -> Ordering) in our import set are sparse.

categorize :: Int -> String
categorize n = case compare n 0 of
  LT -> if n < (-10) then "very neg" else "neg"
  EQ -> "zero"
  GT -> case n `mod` 2 of
    0 -> if n > 100 then "big even" else "even"
    _ -> if n > 99  then "big odd"  else "odd"
