module Main where

import Prelude

import Celsius (Celsius, fromInt, freezing, tenths, toInt, warmer)
import Data.Array (range)
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Console (log)

heatUp :: Celsius -> Int -> Celsius
heatUp degrees step = warmer degrees (step * 2)

main :: Effect Unit
main = do
  let room = fromInt 21
  log (show (toInt room))
  log (show (toInt (warmer room 3)))
  log (show (tenths room + 1))
  log (show (toInt freezing))
  let heated = foldl heatUp freezing (range 1 10)
  log (show (toInt heated))
  log (show (tenths heated))
  log (show (toInt (fromInt (toInt heated * 100000000))))
