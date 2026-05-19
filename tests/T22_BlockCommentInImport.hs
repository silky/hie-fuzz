module T22_BlockCommentInImport where

import Data.List
  ( sort      {- (the comparison sort)
                  spans multiple lines
                  and contains stray parens like ) ( -}
  , reverse   {- inline -} )

-- TARGET: work
-- DIMENSION: block comments inside a multi-line import list are stripped
--
-- The `{- ... -}` block above contains stray `(` and `)` that would throw
-- off the joiner's paren-depth counter. The comment-aware pre-pass blanks
-- it out (across line boundaries) before joining, so we still parse
-- `Data.List -> ImportOnly {sort, reverse}`.
--
-- FORBID: nub
-- FORBID: group
-- FORBID: tails
-- FORBID: permutations

work :: [Int] -> [Int]
work xs = sort (reverse xs)
