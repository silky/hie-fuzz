module D04_List where

-- Tests: many list-typed identifiers (sum, take, reverse) and an Int literal.
-- Expected: identifier swaps to Hoogle alternatives + literal jitter on `3`.
process :: [Int] -> Int
process xs = sum (take 3 (reverse xs))
