module D08_Polymorphic where

-- Limit test: a fully polymorphic body whose only references are local
-- bindings (`f`, `x`). No literals, no external identifiers.
-- Expected: NoApplicableMutation.
apply :: (a -> b) -> a -> b
apply f x = f x
