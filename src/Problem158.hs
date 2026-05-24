-- Project Euler 158: Lexicographical Neighbours
-- Expected answer: 409511334375

main :: IO ()
main = print answer

answer :: Integer
answer = maximum [p n | n <- [1 .. 26]]

p :: Integer -> Integer
p n = choose 26 n * (2 ^ n - n - 1)

choose :: Integer -> Integer -> Integer
choose n k
  | k < 0 || k > n = 0
  | otherwise = product [n - k' + 1 .. n] `div` product [1 .. k']
  where
    k' = min k (n - k)
