module T30_ArithSeqNudge where
-- TARGET: count
-- DIMENSION: ArithSeqNudge ExprPattern - nudges the upper bound of [a..b]
--
-- Body is `[1..10]`. Walker matches the ArithSeq and emits a nudge with
-- delta=1. Rewrite re-emits as `[1..(10 + 1)]`.
--
-- EXPECT_MUTATIONS: 1

count :: [Int]
count = [1..10]
