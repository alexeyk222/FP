-- Project Euler 190: Maximising a Weighted Product
-- Expected answer: 371048281

main :: IO ()
main = print answer

answer :: Integer
answer = sum [floorPm m | m <- [2 .. 15]]

floorPm :: Int -> Integer
floorPm m = numerator `quot` denominator
  where
    numerator = product [(2 * toInteger i) ^ i | i <- [1 .. m]]
    denominator = toInteger (m + 1) ^ (m * (m + 1) `quot` 2)
