module T14_MaybeNothing where
-- TARGET: empty_
-- DIMENSION: expression-level rewrite of `Nothing` (NothingExpr pattern)
--
-- Walker emits two overlapping holes for `Nothing`:
--   1. ExprHole (NothingExpr (Just "Int"))  rewrites to `Just 0`
--   2. IdHole GHC.Internal.Maybe.Nothing    (Hoogle has no in-scope peer; dead)
--
-- The ExprHole carries the day -- every mutation lands on it. The walker
-- discovered the enclosing function's `Maybe Int` signature and stashed
-- `Int` as the inner type; `defaultValueFor "Int"` is `"0"`. When the
-- inner type can't be inferred (or has no `defaultValueFor` sample),
-- the rewrite falls back to `Just undefined` -- which typechecks under any
-- `Maybe a` context but crashes at runtime if forced.
--
-- EXPECT_MUTATIONS: 1
-- EXPECT: =>  empty_ = (Just 0)

empty_ :: Maybe Int
empty_ = Nothing
