module T21_LineCommentInImport where

import Data.List
  ( sort     -- the comparison-sort
  , reverse  -- list reversal
  )

-- TARGET: work
-- DIMENSION: line comments inside a multi-line import list are stripped
--
-- The `--` comments live inside the `(...)` of the import list. The
-- comment-aware pre-pass blanks them out before the joiner balances
-- parens, so we still parse `Data.List -> ImportOnly {sort, reverse}`.
-- Without the pre-pass, the `--` was harmless (no parens in the comment
-- text), but a comment like `-- (NB: also fast)` would have broken the
-- paren-depth counter.
--
-- FORBID: nub
-- FORBID: group
-- FORBID: tails
-- FORBID: permutations

work :: [Int] -> [Int]
work xs = sort (reverse xs)
