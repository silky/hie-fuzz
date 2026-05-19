module T40_ModuleLocalSwap where
-- TARGET: dispatch
-- DIMENSION: module-local same-type candidate discovery
--
-- `pickId` indexes every top-level FunBind in the current module by
-- its rendered type-key. When the hole's type has no Hoogle / registry
-- match, those local functions become candidates. Here `dispatch`
-- references `handleA`; both `handleA` and `handleB` have type
-- `Int -> Int`, so the swap is valid.
--
-- EXPECT: dispatch x = handleB x
-- EXPECT_MUTATIONS: 1

handleA :: Int -> Int
handleA x = x + 1

handleB :: Int -> Int
handleB x = x * 2

dispatch :: Int -> Int
dispatch x = handleA x
