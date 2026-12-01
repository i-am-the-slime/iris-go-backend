module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)

upTo :: Int -> Array Int
upTo n = unfoldr (\i -> if i > n then Nothing else Just (Tuple i (i + 1))) 1

collatz :: Int -> Array Int
collatz = unfoldr \n -> if n == 1 then Nothing else Just (Tuple n (if n `mod` 2 == 0 then n / 2 else 3 * n + 1))

digits :: Int -> Array String
digits = unfoldr \n -> if n == 0 then Nothing else Just (Tuple (show (n `mod` 10)) (n / 10))

main :: Effect Unit
main = do
  log (show (upTo 5))
  log (show (upTo 0))
  let long = upTo 100000
  log (show (Array.length long) <> " " <> show (sum long))
  log (show (collatz 6))
  log (show (digits 9071))
  let shared = upTo 3
  log (show (Array.snoc shared 10) <> " " <> show (Array.snoc shared 20) <> " " <> show shared)
