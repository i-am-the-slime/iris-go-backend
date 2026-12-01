module Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log (show (Array.nub [3, 1, 3, 2, 1, 4, 2]))
  log (show (Array.nub [top, 5, bottom, 5, top, -7]))
  log (show (Array.nub [-3, 70, -3, 0, 70, 129, 0]))
  log (show (Array.nub ([] :: Array Int)))
  let wrapped = map (\i -> (i * 37 + 13) `mod` 251) (Array.range 0 999)
  let distinct = Array.nub wrapped
  log (show (Array.length distinct) <> " " <> show (Array.take 5 distinct))
  log (show (Array.nub [1000000000, 1, 1000000000, -1000000000, 1]))
