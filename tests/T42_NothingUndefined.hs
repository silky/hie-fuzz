module T42_NothingUndefined where
-- TARGET: lookupCustom
-- DIMENSION: NothingExpr refuses to fire when the inner type has no
-- registry sample (no `Just undefined` fallback, ever).
--
-- Custom isn't in `defaultValueFor`, so the `Nothing` here must NOT
-- classify as a `NothingExpr` hole. Other holes (JustApp, the Int
-- literal, the constructor IdHoles) still mutate as usual — this
-- fixture's `EXPECT_MUTATIONS: 1` is satisfied by them.
--
-- FORBID: undefined
-- EXPECT_MUTATIONS: 1

data Custom = MkCustom Int deriving Show

lookupCustom :: Bool -> Maybe Custom
lookupCustom True  = Just (MkCustom 1)
lookupCustom False = Nothing
