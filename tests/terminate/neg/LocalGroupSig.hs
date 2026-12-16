{-@ LIQUID "--expect-any-error" @-}
-- | LocalGroupSig from terminate/pos without termination metrics. The default
--   metric is the first argument, which increases, so this must be reported
--   as a termination error rather than panic.
module LocalGroupSig (count) where

count :: [Int] -> Bool
count = go 0
  where
    go off xs = case xs of
      [] -> True
      (c : xs')
        | c <= 0x7F -> go (off + 1) xs'
        | otherwise -> more off xs'

    more :: Int -> [Int] -> Bool
    more off xs = go (off + 1) xs
