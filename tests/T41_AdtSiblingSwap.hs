module T41_AdtSiblingSwap where
-- TARGET: decide
-- DIMENSION: nullary ADT constructor sibling swap
--
-- For data types whose constructors are all nullary, `lookupSiblingConstructors`
-- offers each constructor's siblings as IdHole candidates. `OK`, `Err`,
-- `Pending` are all `:: Status` (arity 0) so swapping between them is
-- guaranteed type-safe.
--
-- EXPECT_MUTATIONS: 1

data Status = OK | Err | Pending deriving (Show, Eq)

decide :: Int -> Status
decide n
  | n > 0     = OK
  | n < 0     = Err
  | otherwise = Pending
