module T10_StringConcat where
-- TARGET: banner
-- DIMENSION: string-heavy expressions, many literals of different kinds
--
-- Mutation surface:
--   LitHoles (String): "=== ", " (", " items, version ", ") ===", "\n"
--   LitHoles (Int):    42
--   LitHoles (Char):   '*'
--   IdHoles (Prelude): (++), show, replicate, length, (+)
--
-- Expected outcomes over a sweep:
--   - String literals replaced by QC-generated Strings (will be wild --
--     escapes, unicode, etc. -- and may not pretty-print well; that's fine).
--   - Char literal '*' replaced by another arbitrary Char.
--   - show, length, replicate should each have at least one swap.

banner :: String -> Int -> String
banner name n =
  "=== "
    ++ name
    ++ " ("
    ++ show n
    ++ " items, version "
    ++ show 42
    ++ ") ==="
    ++ replicate (length name + n) '*'
    ++ "\n"
