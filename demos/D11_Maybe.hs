module D11_Maybe where

-- Limit test: a constructor (`Just`) used in a pattern, plus an Int literal.
-- `Maybe Int` is not in our Registry. The constructor `Just` is an HsVar
-- with a real Module — so it should classify as IdHole and Hoogle-query for
-- ":: a -> Maybe a", returning a tiny set of alternatives (basically Just,
-- pure, return). We expect substitutions to be rare or no-op.
fromMaybeOr :: Int -> Maybe Int -> Int
fromMaybeOr d Nothing  = d
fromMaybeOr _ (Just n) = n + 1
