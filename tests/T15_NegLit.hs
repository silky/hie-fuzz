module T15_NegLit where
-- TARGET: ranges
-- DIMENSION: negative-literal hole boundaries
--
-- A literal like `-10` is parsed in Haskell as `negate 10` and lowered in
-- the HIE tree as `HsPar (NegApp (HsOverLit 10))`. The walker classifies
-- the inner HsOverLit and so the literal hole's span covers only the
-- digits `10`, not the leading `-` or the surrounding parens. When the
-- QC sampler returns a new negative value, `parenIfNeg` wraps it in its
-- own parens, producing `(-(-N))` -- valid Haskell, but ugly and likely
-- a bug a future user would file.
--
-- The fix is in the walker: when an HsPar wraps a NegApp wrapping a
-- literal, classify the *outer* HsPar node as the LitHole so the splice
-- replaces `(-10)` whole. The new value renders with at most one pair
-- of parens, no nesting.
--
-- This binding has four negative-literal sites and 13 mutable holes total,
-- so across a sweep we should hit several negative-literal mutations.
-- FORBID matches the buggy nested-paren pattern.
--
-- FORBID: (-(-

ranges :: Int -> String
ranges n
  | n < (-100) = "very neg"
  | n < (-10)  = "neg"
  | n > 10     = "pos"
  | n > 100    = "very pos"
  | otherwise  = "near zero"
