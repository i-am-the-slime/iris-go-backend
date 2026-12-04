module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref as Ref

data Shape = Circle Number | Rect Number Number

data Chain = End | Link Int Chain

area :: Shape -> Number
area = case _ of
  Circle radius -> 3.0 * radius * radius
  Rect width height -> width * height

chainSum :: Chain -> Int
chainSum = case _ of
  End -> 0
  Link value rest -> value + chainSum rest

main :: Effect Unit
main = do
  counter <- Ref.new 4
  count <- Ref.read counter
  let shapes = Array.range 1 count <#> \index -> if index `mod` 2 == 0 then Circle 1.0 else Rect 2.0 3.0
  let total = foldl (\sum shape -> sum + area shape) 0.0 shapes
  let chain = foldl (\rest value -> Link value rest) End (Array.range 1 count)
  when (total < 0.0 || chainSum chain /= 10) do
    throw "the shapes or the chain are wrong"
