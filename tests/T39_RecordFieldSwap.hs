module T39_RecordFieldSwap where
-- TARGET: tweak
-- DIMENSION: RecordFieldSwap ExprPattern - swap two same-typed field updates
--
-- The body builds `r { fA = x, fB = y }` where both x and y are Int. The
-- walker matches the RecordUpd, finds two same-typed value children, and
-- emits a swap. Rewrite is `r { fA = y, fB = x }`.
--
-- EXPECT_MUTATIONS: 1

data Pair = Pair { fA :: Int, fB :: Int }

tweak :: Pair -> Int -> Int -> Pair
tweak r x y = r { fA = x, fB = y }
