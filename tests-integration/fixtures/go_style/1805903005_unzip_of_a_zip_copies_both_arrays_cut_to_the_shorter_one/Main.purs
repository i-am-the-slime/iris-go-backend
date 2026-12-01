module Main where

import Prelude

import Data.Array as Array
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let xs = [1, 2, 3, 4]
  let ys = ["a", "b", "c"]
  let Tuple lefts rights = Array.unzip (Array.zip xs ys)
  log (show lefts <> " " <> show rights)
  let Tuple same others = Array.unzip (Array.zip ys xs)
  log (show same <> " " <> show others)
  let Tuple none nothing = Array.unzip (Array.zip ([] :: Array Int) xs)
  log (show none <> " " <> show nothing)
  let Tuple grown _ = Array.unzip (Array.zip xs xs)
  log (show (Array.snoc grown 5) <> " " <> show (Array.snoc grown 6) <> " " <> show xs)
  let Tuple swappedLefts swappedRights = Array.unzip (Array.zipWith (\x y -> Tuple y x) xs ys)
  log (show swappedLefts <> " " <> show swappedRights)
