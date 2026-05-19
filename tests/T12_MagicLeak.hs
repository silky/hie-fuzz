module T12_MagicLeak where
-- TARGET: noisy
-- DIMENSION: GHC.Base "magic" functions leaking into mutation output
--
-- The constraint-stripped fallback query (`Enum a => a -> a` -> `a -> a`)
-- pulls in GHC.Base macro functions that satisfy the type but are
-- semantically uninteresting: lazy, inline, noinline, breakpoint, asTypeOf.
-- They're legitimately re-exported through Prelude / GHC.Base, so a
-- module-level filter can't reject them; they need a name-level blacklist.
--
-- This binding is wall-to-wall `Enum a => a -> a` and `Num a => a -> a`
-- identifiers (7 of them). Across 10 sweeps the FORBID names should
-- statistically appear several times if the blacklist isn't in place.
--
-- FORBID: lazy
-- FORBID: inline
-- FORBID: noinline
-- FORBID: breakpoint
-- FORBID: asTypeOf

noisy :: Int -> Int
noisy n = succ (pred (succ (pred (negate (abs (signum n))))))
