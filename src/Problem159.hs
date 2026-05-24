{-# LANGUAGE BangPatterns #-}

-- Project Euler 159: Digital Root Sums of Factorisations
-- Expected answer: 14489159

import Control.Monad (foldM, forM_, when)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

limit :: Int
limit = 1000000

main :: IO ()
main = do
  mdrs <- newArray (0, limit - 1) (0 :: Int) :: IO (IOUArray Int Int)

  forM_ [2 .. limit - 1] $ \n ->
    writeArray mdrs n (digitalRoot n)

  forM_ [2 .. limit - 1] $ \a -> do
    va <- readArray mdrs a
    let !maxB = (limit - 1) `quot` a
    forM_ [2 .. maxB] $ \b -> do
      vb <- readArray mdrs b
      let !prodAB = a * b
          !candidate = va + vb
      old <- readArray mdrs prodAB
      when (candidate > old) $ writeArray mdrs prodAB candidate

  ans <- foldM
    (\ !acc n -> do
        v <- readArray mdrs n
        return $! acc + v)
    0
    [2 .. limit - 1]
  print (ans :: Int)

digitalRoot :: Int -> Int
digitalRoot n = 1 + (n - 1) `rem` 9
