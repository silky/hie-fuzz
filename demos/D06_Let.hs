module D06_Let where

-- Tests: let-bindings inside the body. Holes nested in the let RHS.
-- Expected: mutations on {10, 20, 3, +, *}.
calc :: Int
calc = let a = 10
           b = 20
       in a + b * 3
