module T19_HidingImport where

import Prelude hiding (head, tail)

-- TARGET: top
-- DIMENSION: `import X hiding (...)` removes names from a module's exports
--
-- Without hiding support, our parser would treat the import above as a
-- plain `import Prelude` -- Prelude in scope, everything in. With
-- hiding parsed, the entry is `Prelude -> ImportHiding {head, tail}`,
-- so any Hoogle candidate attributed to Prelude with name `head` or
-- `tail` is rejected.
--
-- Both `head` and `tail` are common results for `[a] -> a` and
-- `[a] -> [a]` queries respectively. The body uses `last (init xs)`,
-- whose Hoogle alternatives normally include `head` and `tail`. After
-- the fix, those mutations are filtered out, and the source the user
-- wrote without `head`/`tail` access stays compileable.
--
-- FORBID: head
-- FORBID: tail

top :: [Int] -> Int
top xs = last (init xs)
