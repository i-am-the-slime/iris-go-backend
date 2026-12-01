module Main where

import Prelude

import Data.List (List(..), (:))
import Data.List as List
import Effect (Effect)
import Effect.Console (log)

ackCps :: forall r. Int -> Int -> (Int -> r) -> r
ackCps 0 n k = k (n + 1)
ackCps m 0 k = ackCps (m - 1) 1 k
ackCps m n k = ackCps m (n - 1) (\v -> ackCps (m - 1) v k)

sumCps :: forall r. List Int -> (Int -> r) -> r
sumCps Nil k = k 0
sumCps (x : xs) k
  | x < 0 = sumCps xs k
  | otherwise = sumCps xs (\s -> k (s + x))

depthCps :: forall r. Int -> (String -> r) -> r
depthCps n k = case n of
  0 -> k "leaf"
  _ ->
    let
      half = n / 2
    in
      depthCps half \left -> depthCps (n - half - 1) \right -> k ("(" <> left <> " " <> right <> ")")

twice :: Int -> (Int -> Int) -> Int
twice 0 k = k 1
twice n k = k (twice (n - 1) k)

main :: Effect Unit
main = do
  log (show (ackCps 2 3 identity))
  log (ackCps 3 3 show)
  log (show (sumCps (List.range (-3) 100) (_ * 2)))
  log (depthCps 6 identity)
  log (show (twice 5 (_ + 3)))
