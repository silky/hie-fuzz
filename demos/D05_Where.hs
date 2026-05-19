module D05_Where where

-- Tests: whether holes inside `where` clauses are walked along with the main
-- body. The function span should cover the where-block.
-- Expected: mutations on {1, 2, +, *} from either body.
total :: Int -> Int
total n = doubled + 1
  where
    doubled = n * 2
