{-# LANGUAGE NoImplicitPrelude #-}
module T20_NoImplicitPrelude where

import Data.List (sort, reverse)
import GHC.Types (Int)

-- TARGET: top
-- DIMENSION: `NoImplicitPrelude` is detected
--
-- Source opts out of the implicit Prelude. The walker used to insert a
-- synthetic `Prelude -> ImportAll` regardless, which would offer Hoogle
-- candidates that aren't really visible at the call site.
--
-- With the fix, the import map no longer carries Prelude here. The user
-- explicitly imported `sort` and `reverse` from `Data.List`; mutations
-- between those two are still produced (they're the same `[a] -> [a]`
-- shape and Hoogle returns each as a candidate for the other).
--
-- EXPECT_MUTATIONS: 1

top :: [Int] -> [Int]
top xs = sort (reverse xs)
