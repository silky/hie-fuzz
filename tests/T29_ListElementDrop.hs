module T29_ListElementDrop where
-- TARGET: pick
-- DIMENSION: ListElementDrop ExprPattern - drops first element of a list
--
-- Body is `[10, 20, 30]`. The matcher emits a ListElementDrop whose
-- span covers the first element (10). The rewrite splices a list missing
-- that element: `[20, 30]`.
--
-- EXPECT: pick = [20, 30]
-- EXPECT_MUTATIONS: 1

pick :: [Int]
pick = [10, 20, 30]
