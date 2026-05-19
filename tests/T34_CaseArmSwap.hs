module T34_CaseArmSwap where
-- TARGET: classify
-- DIMENSION: CaseArmSwap ExprPattern - swap two case arms
--
-- `case n of 0 -> "zero"; _ -> "other"`. Walker matches HsCase with ≥2
-- Match children; emits a swap. Rewrite produces:
--   case n of _ -> "other"; 0 -> "zero"
-- which still typechecks (the order matters for matching).
--
-- EXPECT_MUTATIONS: 1

classify :: Int -> String
classify n = case n of
  0 -> "zero"
  _ -> "other"
