module T23_ListConsAppend where
-- TARGET: combine
-- DIMENSION: registry injection of (:) and (++) for cons/append-shaped holes.
--
-- Mutation surface:
--   IdHoles:
--     (:)  :: a -> [a] -> [a]     (registry-injected, Hoogle under-returns)
--     (++) :: [a] -> [a] -> [a]   (registry-injected)
--
-- Expected outcomes over a sweep:
--   - The `(:)` use can swap to other `a -> [a] -> [a]` candidates Hoogle finds.
--   - The `(++)` use can swap to other `[a] -> [a] -> [a]` candidates.
--
-- EXPECT_MUTATIONS: 1

combine :: [Int] -> [Int] -> [Int]
combine xs ys = (1 : xs) ++ ys
