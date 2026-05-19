module T18_MultilineImport where

import Data.List
  ( sort
  , reverse
  )

-- TARGET: work
-- DIMENSION: multi-line import lists are parsed precisely
--
-- The import above spans four source lines. The line-based parser used
-- to see only `import Data.List` (first line), miss the parenthesised
-- list, and treat Data.List as whole-module imported. With the joiner
-- in place we get `Data.List -> ImportOnly {sort, reverse}` -- meaning
-- only these two names from Data.List are admissible candidates.
--
-- The body uses `sort` and `reverse`, both `[a] -> [a]`. Hoogle responds
-- with many Data.List functions of that shape (`nub`, `group`, `tails`,
-- `permutations`, `dropWhileEnd`, …). With multi-line parsing those are
-- all rejected; without it they slip through and the mutated source
-- fails to compile.
--
-- FORBID: nub
-- FORBID: group
-- FORBID: tails
-- FORBID: permutations

work :: [Int] -> [Int]
work xs = sort (reverse xs)
