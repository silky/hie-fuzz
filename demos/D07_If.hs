module D07_If where

-- Tests: if/then/else branching, plus a unary identifier (negate).
-- Expected: mutations on {0, <, negate} (negate is `Num a => a -> a`).
abs' :: Int -> Int
abs' n = if n < 0 then negate n else n
