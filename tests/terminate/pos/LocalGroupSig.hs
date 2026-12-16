-- | Two where-bound functions calling each other, with a GHC type signature
--   on only one of them. GHC typechecks the unsigned 'go' on its own, so it
--   desugars to
--
--   > go = letrec go0 = \off xs -> ... in go0
--
--   inside the letrec that also binds 'more'. This used to panic with
--   "Prelude.!!: index too large" or "makeTermEnvs: no terminating expression
--   for go".
module LocalGroupSig (count) where

count :: [Int] -> Bool
count = go 0
  where
    {-@ go :: Int -> xs:[Int] -> Bool / [len xs, 0] @-}
    go off xs = case xs of
      [] -> True
      (c : xs')
        | c <= 0x7F -> go (off + 1) xs'
        | otherwise -> more off xs'

    {-@ more :: Int -> xs:[Int] -> Bool / [len xs, 1] @-}
    more :: Int -> [Int] -> Bool
    more off xs = go (off + 1) xs
