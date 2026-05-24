{-# LANGUAGE BangPatterns #-}

-- Project Euler 151: A Preference for A5
-- Expected answer: 0.464399

import qualified Data.Map.Strict as M
import Data.List (foldl')
import Text.Printf (printf)

type State = (Int, Int, Int, Int)  -- counts of A2, A3, A4, A5 sheets
type Memo = M.Map State Rational

main :: IO ()
main = printf "%.6f\n" (fromRational answer :: Double)

answer :: Rational
answer = fst (expected (1, 1, 1, 1) M.empty)

expected :: State -> Memo -> (Rational, Memo)
expected s memo
  | sheets s == 0 = (0, memo)
  | otherwise =
      case M.lookup s memo of
        Just v  -> (v, memo)
        Nothing ->
          let !total = sheets s
              !base = if total == 1 && s /= (0, 0, 0, 1) then 1 else 0
              (value, memo') = foldl' (addChoice total) (base, memo) (choices s)
              !memo'' = M.insert s value memo'
          in (value, memo'')

addChoice :: Int -> (Rational, Memo) -> (Int, State) -> (Rational, Memo)
addChoice total (!acc, !memo) (!count, !nextState) =
  let (ev, memo') = expected nextState memo
      !prob = toRational count / toRational total
  in (acc + prob * ev, memo')

sheets :: State -> Int
sheets (a2, a3, a4, a5) = a2 + a3 + a4 + a5

choices :: State -> [(Int, State)]
choices (a2, a3, a4, a5) = concat
  [ if a2 > 0 then [(a2, (a2 - 1, a3 + 1, a4 + 1, a5 + 1))] else []
  , if a3 > 0 then [(a3, (a2, a3 - 1, a4 + 1, a5 + 1))] else []
  , if a4 > 0 then [(a4, (a2, a3, a4 - 1, a5 + 1))] else []
  , if a5 > 0 then [(a5, (a2, a3, a4, a5 - 1))] else []
  ]
