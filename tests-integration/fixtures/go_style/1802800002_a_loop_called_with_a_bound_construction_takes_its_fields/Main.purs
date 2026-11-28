module Main where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as Partial
import Effect (Effect)
import Effect.Console (log)
import Partial.Unsafe (unsafePartial)

data Fixed h = Fixed (Array Int) (STArray h Int)

swap :: forall h. Int -> Int -> Fixed h -> ST h Unit
swap i j (Fixed _ cells) = unsafePartial do
  x <- Partial.peek i cells
  y <- Partial.peek j cells
  Partial.poke i y cells
  Partial.poke j x cells

lastPosition :: forall h. Fixed h -> Int
lastPosition (Fixed original _) = Array.length original - 1

reversed :: Array Int -> Array Int
reversed values = ST.run do
  cells <- STArray.thaw values
  let fixed = Fixed values cells
  swapInwards fixed 0 (lastPosition fixed)
  STArray.unsafeFreeze cells
  where
  swapInwards :: forall h. Fixed h -> Int -> Int -> ST h Unit
  swapInwards fixed left right = when (left < right) do
    swap left right fixed
    swapInwards fixed (left + 1) (right - 1)

data Shape = Circle Number | Square Number

area :: Shape -> Number
area = case _ of
  Circle radius -> 3.0 * radius * radius
  Square side -> side * side

main :: Effect Unit
main = do
  log (show (reversed [ 1, 2, 3, 4, 5 ]))
  log (show (reversed [ 1, 2 ]))
  log (show (reversed [ 7 ]))
  log (show (reversed []))
  let circle = Circle 1.0
  let square = Square 2.0
  log (show [ area circle, area square ])
