module T09_NonPreludeImport where

import Data.Maybe (fromMaybe, isJust, isNothing, maybe)
import Data.List  (sort, nub, group)

-- TARGET: analyze
-- DIMENSION: identifier resolution for non-Prelude imports
--
-- Unlike D11_Maybe (which uses pattern matching), this fixture exercises
-- *function-level* identifiers from `Data.Maybe` and `Data.List`. Hoogle
-- alternatives for these should be filtered by the explicit import lists.
-- If the import parser misses these, the IdHoles will be empty and the
-- only mutations we'll see are the literal swaps.
--
-- Mutation surface:
--   LitHoles (Int): 0, 1, 2, 10, 20, 30, 40
--   IdHoles (Data.Maybe + Data.List + Prelude):
--     fromMaybe, isJust, isNothing, maybe, length, nub, sort, group, (+)
--
-- Expected outcomes over a sweep:
--   - isJust <-> isNothing.
--   - fromMaybe <-> maybe (both `b -> Maybe b -> b`-ish after eta-expansion).
--   - sort, nub, group should produce some alternatives if Hoogle has
--     enough `[a] -> [a]` / `Eq a => [a] -> [a]` candidates in scope.

analyze :: Maybe Int -> [Int] -> Int
analyze ma xs =
  fromMaybe 0 ma
    + maybe 1 (+ 2) ma
    + (if isJust ma then 10 else 20)
    + (if isNothing ma then 30 else 40)
    + length (nub (sort xs))
    + length (group xs)
