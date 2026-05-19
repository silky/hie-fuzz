module T31_QualifiedSwap where
-- TARGET: rev
-- DIMENSION: identifier substitution under a qualified import.
--
-- `L.reverse` is reached through `import qualified Data.List as L`.
-- Pre-Phase-4 this identifier was skipped entirely (Data.List wasn't in
-- the unqualified import set). Phase 4 records the qualifier, the walker
-- emits an IdHole for `L.reverse`, and the picker re-qualifies the
-- chosen candidate so the splice stays in-scope (e.g. `L.sort`).
--
-- We use `reverse :: [a] -> [a]` so Hoogle's same-type peers (`tail`,
-- `init`, etc.) are plentiful enough to ensure at least one viable
-- candidate beyond the original. EXPECT_MUTATIONS: 1 guarantees the
-- walker+picker chain produces a non-trivial mutation.
--
-- EXPECT_MUTATIONS: 1
-- FORBID: L.L.

import qualified Data.List as L

rev :: [Int] -> [Int]
rev xs = L.reverse xs
