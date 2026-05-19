module D02_Bool where

-- Tests: Bool and comparison operators (Ord), &&, literal Ints in a Bool context.
-- Expected: mutations on {0, 100, &&, <, >} via Hoogle/Registry.
inRange :: Int -> Bool
inRange n = n > 0 && n < 100
