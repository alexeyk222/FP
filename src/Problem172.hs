-- Project Euler 172: Few Repeated Digits
-- Expected answer: 227485267000992000

main :: IO ()
main = print answer

answer :: Integer
answer = enumerateCounts 0 18 []

enumerateCounts :: Int -> Int -> [Int] -> Integer
enumerateCounts digit remaining reversedCounts
  | digit == 10 =
      if remaining == 0
        then ways (reverse reversedCounts)
        else 0
  | otherwise = sum
      [ enumerateCounts (digit + 1) (remaining - c) (c : reversedCounts)
      | c <- [0 .. min 3 remaining]
      ]

ways :: [Int] -> Integer
ways counts@(c0 : rest) = total - leadingZero
  where
    total = fact 18 `div` product (map fact counts)
    leadingZero
      | c0 == 0 = 0
      | otherwise = fact 17 `div` (fact (c0 - 1) * product (map fact rest))
ways _ = 0

fact :: Int -> Integer
fact n = product [1 .. toInteger n]
