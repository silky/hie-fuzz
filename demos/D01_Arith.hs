module D01_Arith where

-- Tests: many Int literals, several different operators.
-- Expected: each run mutates one of {2, 3, 4, 7, +, -, *}.
compute :: Int -> Int -> Int
compute x y = (x * 2) + (y - 3) * 4 + 7
