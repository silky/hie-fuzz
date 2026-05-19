module D03_String where

-- Tests: String literals and ++ identifier.
-- Expected: ++ → some other String -> String -> String op (rare),
--           "Hello, " or "!" replaced by an arbitrary QC String (escape-y).
greet :: String -> String
greet name = "Hello, " ++ name ++ "!"
