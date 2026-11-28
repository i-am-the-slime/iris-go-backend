module Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Effect (Effect)
import Effect.Console (log)

squaresUpTo :: Int -> Int -> Array Int
squaresUpTo size count = STArray.run do
  cells <- STArray.unsafeThaw (Array.replicate size 0)
  ST.for 0 count \position -> void (STArray.poke position (position * position) cells)
  pure cells

keptZeroes :: Int -> { zeroes :: Array Int, poked :: Array Int }
keptZeroes size = do
  let zeroes = Array.replicate size 0
  let poked = STArray.run (STArray.thaw zeroes >>= \cells -> STArray.poke 0 7 cells $> cells)
  { zeroes, poked }

main :: Effect Unit
main = do
  log (show (squaresUpTo 4 4))
  log (show (squaresUpTo 3 5))
  log (show (squaresUpTo 0 2))
  log (show (squaresUpTo (-2) 2))
  log (show (keptZeroes 3))
