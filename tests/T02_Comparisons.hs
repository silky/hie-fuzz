module T02_Comparisons where
-- TARGET: classify
-- DIMENSION: comparison & Bool combinator density
--
-- Mutation surface:
--   LitHoles (Int):    0, 10, 100, 1000
--   LitHoles (String): "neg", "zero", "small", "med", "big", "edge"
--   IdHoles (Prelude): (<) (==) (>) (&&) (/=) (>=) (<=) (||) not
--
-- Expected outcomes over a sweep:
--   - Comparison operators should swap among same-class peers (e.g. < -> >).
--   - && / || should swap with each other.
--   - String literals should be replaced by QC-generated Strings.

classify :: Int -> String
classify n
  | n < 0                      = "neg"
  | n == 0                     = "zero"
  | n > 0 && n /= 10           = "small"
  | n >= 10 && n <= 100        = "med"
  | n > 100 || not (n == 1000) = "big"
  | otherwise                  = "edge"
