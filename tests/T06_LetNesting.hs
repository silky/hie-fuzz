module T06_LetNesting where
-- TARGET: nested
-- DIMENSION: walker must descend into nested `let` bindings
--
-- Similar to T05 but the inner scopes are introduced by `let` rather than
-- `where`. Holes at three nesting depths should all be reachable.
--
-- Mutation surface:
--   LitHoles (Int): 1, 2, 3, 4, 5, 6, 7, 8
--   IdHoles (Prelude):
--     (+), (-), (*), div, mod, abs, succ, max, min
--
-- Expected outcomes over a sweep:
--   - Mutations should appear at every nesting depth, not just the outer
--     binding. If only the top-level `max a b + min e 8` gets touched, the
--     walker is bailing at the let boundary.

nested :: Int -> Int
nested n =
  let a = n + 1
      b = let c = a * 2
              d = c `div` 3
          in c - d * 4
      e = let f = b `mod` 5
              g = abs (f + 6)
          in succ g - 7
  in max a b + min e 8
