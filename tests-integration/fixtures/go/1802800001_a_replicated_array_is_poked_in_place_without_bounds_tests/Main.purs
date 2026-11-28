module Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray

squares :: Int -> Array Int
squares count = STArray.run do
  cells <- STArray.unsafeThaw (Array.replicate count 0)
  ST.for 0 count \position -> void (STArray.poke position (position * position) cells)
  pure cells

thawedSquares :: Int -> Array Int
thawedSquares count = STArray.run do
  cells <- STArray.thaw (Array.replicate count 0)
  ST.for 0 count \position -> void (STArray.poke position (position * position) cells)
  pure cells

main :: Int -> { squares :: Array Int, thawed :: Array Int }
main count = { squares: squares count, thawed: thawedSquares count }
