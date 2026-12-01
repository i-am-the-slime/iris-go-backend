module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Console (log)

type Stage = { scale :: Int, shift :: Int }

stageOf :: Stage -> Int -> Int
stageOf stage x = (x * stage.scale + stage.shift) `mod` 1009

pipelineOf :: Array Stage -> Int -> Int
pipelineOf stages = foldl (\acc stage -> acc >>> stageOf stage) identity stages

twiceEach :: Array Int -> Int -> Int
twiceEach steps = foldl (\acc step -> \x -> acc x + acc (x + step)) identity steps

main :: Effect Unit
main = do
  let stages = Array.range 1 6 <#> \i -> { scale: i + 1, shift: i * i * 7 }
  let pipeline = pipelineOf stages
  log (show (pipeline 1))
  log (show (map pipeline [ 2, 3, 4 ]))
  log (show (pipelineOf [] 42))
  log (show (pipelineOf (Array.reverse stages) 1))
  log (show (twiceEach [ 1, 2, 3 ] 5))
