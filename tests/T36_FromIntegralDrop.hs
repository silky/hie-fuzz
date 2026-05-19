module T36_FromIntegralDrop where
-- TARGET: roundtrip
-- DIMENSION: FromIntegralDrop ExprPattern - strip a no-op fromIntegral.
--
-- The body has `fromIntegral n :: Int -> Int`. Because the input and
-- output types match, `fromIntegral` is a no-op here (it resolves to
-- identity via Num overloading). The walker matches the HsApp; the
-- restricted matcher fires only when the arg type equals the app
-- result type, which holds here. Dropping the wrapper produces
-- `roundtrip n = n`, which still typechecks.
--
-- A real width conversion like `Int -> Integer` would NOT fire the
-- matcher (arg type Int /= result type Integer), so no broken mutation
-- is ever produced.
--
-- EXPECT_MUTATIONS: 1

roundtrip :: Int -> Int
roundtrip n = fromIntegral n
