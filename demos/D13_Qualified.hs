module D13_Qualified where

import qualified Data.List as L

-- Qualified-import demo. The parser now records `as L` and the walker
-- accepts identifiers reached through the qualifier; the picker uses the
-- qualifier map to re-qualify any replacement that isn't otherwise
-- in scope. For `:: Ord a => [a] -> [a]` Hoogle only returns `sort`
-- from Data.List (same name as the original, so filtered out), which
-- means `L.sort` typically doesn't mutate here on identifier alone --
-- the literal `[3, 1, 2]` is the more productive mutation site. See
-- `tests/T31_QualifiedSwap.hs` for a positive-mutation fixture.
sorted :: [Int]
sorted = L.sort [3, 1, 2]
