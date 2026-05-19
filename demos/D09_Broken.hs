module D09_Broken where

-- Limit test: file does not typecheck.
-- Expected: DriverFailed (GHC compile error surfaced).
bad :: Int
bad = "hello"
