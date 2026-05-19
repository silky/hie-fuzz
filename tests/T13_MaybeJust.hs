module T13_MaybeJust where
-- TARGET: lift
-- DIMENSION: combined identifier + expression-level mutation of `Just <arg>`
--
-- Three mutation paths cover this binding:
--   1. Id-level swap via the constructor-family registry:
--        `Just` -> `pure`   (Control.Applicative)
--        `Just` -> `return` (Control.Monad)
--      The replacement substitutes the inner HsVar only, so the argument
--      remains: `lift n = pure n`.
--   2. Expression-level rewrite via the `JustApp` pattern in the walker:
--        `Just <arg>` -> `Nothing`
--      The replacement covers the whole HsApp span and discards the arg.
--
-- The Walk dump should show two holes here -- an `Expr JustApp` and an
-- `Id GHC.Internal.Maybe.Just` -- and across the sweep we should see at
-- least two distinct outputs including the Nothing rewrite.
--
-- EXPECT_MUTATIONS: 2
-- EXPECT: =>  lift n = Nothing

lift :: Int -> Maybe Int
lift n = Just n
