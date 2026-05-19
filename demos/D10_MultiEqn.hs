module D10_MultiEqn where

-- Tests: a function with multiple equations. We currently locate only the
-- first FunBind whose name matches; both clauses of `factorial` belong to
-- one binding, so all of them should be in scope. Pattern-match `0` is a
-- LitHole, recursion `factorial` is a local Name (skip).
-- Expected: mutations on {0, 1, *, -, the inner 1}.
factorial :: Int -> Int
factorial 0 = 1
factorial n = n * factorial (n - 1)
