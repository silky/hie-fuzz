module T35_PatWildcard where
-- TARGET: ignoreSecond
-- DIMENSION: PatWildcard ExprPattern - replace an unused VarPat with `_`
--
-- `ignoreSecond a b = a` binds both `a` and `b` but only uses `a`. The
-- walker scans the function body for `Use` markers on identifiers; `b`
-- is bound but never referenced, so the matcher emits a PatWildcard
-- hole at `b`'s position. Rewrite: `ignoreSecond a _ = a`.
--
-- EXPECT: ignoreSecond a _ = a
-- EXPECT_MUTATIONS: 1

ignoreSecond :: Int -> Int -> Int
ignoreSecond a b = a
