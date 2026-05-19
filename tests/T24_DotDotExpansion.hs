module T24_DotDotExpansion where

import Data.List.NonEmpty (NonEmpty(..))

-- TARGET: singleton
-- DIMENSION: `Foo(..)` for a type not in the static `knownConstructors`
-- table is expanded via `ghc -e ":info ..."` at startup. With the fix,
-- the constructor `(:|)` is admissible in the Hoogle filter (it's the
-- only way the splice can reach it). Without the fix, `(:|)` was silently
-- dropped from the import's visible set.
--
-- The classifier dump (the golden) lists `(:|)` as an `Id` hole with type
-- `a -> [a] -> NonEmpty a`. Before the fix it was *missing* from the hole
-- list because the `nameVisible` filter rejected it (its module entry only
-- carried `NonEmpty`, not `:|`). The visible swap surface is narrow --
-- nothing in scope has that exact `a -> [a] -> NonEmpty a` shape --
-- so this fixture asserts the classification, not the sweep.

singleton :: Int -> NonEmpty Int
singleton x = x :| []
