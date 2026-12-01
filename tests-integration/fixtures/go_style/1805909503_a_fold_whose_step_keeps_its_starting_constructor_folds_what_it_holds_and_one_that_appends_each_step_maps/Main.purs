module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Console (log)

data Tally = Counted Int | Broken String

showTally :: Tally -> String
showTally (Counted n) = "counted " <> show n
showTally (Broken why) = "broken " <> why

tally :: Array Int -> Tally
tally = foldl step (Counted 0)
  where
  step (Counted n) x = Counted (n + x * x)
  step broken _ = broken

checksum :: Maybe (Array Int) -> Int
checksum Nothing = -1
checksum (Just values) = sum values

main :: Effect Unit
main = do
  let values = Array.range 1 100
  log (show (checksum (traverse (\value -> Just (value + 1)) values)))
  log (show (checksum (traverse (\value -> if value > 50 then Nothing else Just value) values)))
  log (show (checksum (traverse (\value -> if value > 500 then Nothing else Just value) values)))
  log (show (traverse (\value -> Just (value * 2)) [1, 2, 3]))
  log (show (traverse (\value -> Just value) ([] :: Array Int)))
  log (showTally (tally values))
  log (showTally (tally []))
  log (show (foldl (\acc value -> Array.snoc acc (value * 3)) [] [1, 2, 3, 4]))
  log (show (foldl (\acc value -> Array.snoc acc (value * 3)) [0] [1, 2, 3, 4]))
  log (show (sum (foldl (\acc value -> Array.snoc acc (value - 1)) [] values)))
