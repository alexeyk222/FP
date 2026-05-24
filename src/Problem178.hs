{-# LANGUAGE BangPatterns #-}

-- Project Euler 178: Step Numbers
-- Expected answer: 126461847755

import Data.Bits (bit, setBit, shiftL)
import qualified Data.Map.Strict as M

type State = (Int, Int) -- last digit, mask of used decimal digits

fullMask :: Int
fullMask = (1 `shiftL` 10) - 1

main :: IO ()
main = print answer

answer :: Integer
answer = go 1 initial 0
  where
    initial = M.fromList [((d, bit d), 1 :: Integer) | d <- [1 .. 9]]

    go :: Int -> M.Map State Integer -> Integer -> Integer
    go !len !dp !acc
      | len > 40 = acc
      | otherwise =
          let !acc' = acc + sum [c | ((_, mask), c) <- M.toList dp, mask == fullMask]
          in if len == 40 then acc' else go (len + 1) (step dp) acc'

step :: M.Map State Integer -> M.Map State Integer
step dp = M.fromListWith (+) $ concatMap next (M.toList dp)
  where
    next ((d, mask), count) =
      [((d - 1, setBit mask (d - 1)), count) | d > 0] ++
      [((d + 1, setBit mask (d + 1)), count) | d < 9]
