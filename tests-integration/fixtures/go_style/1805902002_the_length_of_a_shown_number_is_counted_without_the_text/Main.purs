module Main where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Number as Number
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)

numbers :: Array Number
numbers = [ 0.0, -0.0, 0.25, -54.5, 3.0, 99999.875, 100000.5, 0.1, 1.0e21, 1.0e-7, 1.0 / 1024.0, Number.nan, Number.infinity ]

main :: Effect Unit
main = do
  log (show (map (\n -> CodeUnits.length (show n)) numbers))
  log (show (map show numbers))
  log (show (Array.foldl (\total i -> total + CodeUnits.length (show i)) 0 [ 0, 7, -12, 123456, Int.round 1.0e9 ]))
  log (show (map (\i -> Int.toNumber i + 0.75) [ 1, -2, 40 ]))
