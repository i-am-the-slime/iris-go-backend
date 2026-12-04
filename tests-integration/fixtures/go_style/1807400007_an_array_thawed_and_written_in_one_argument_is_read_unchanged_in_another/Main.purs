module Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Effect (Effect)
import Effect.Console (log)

pokeFirstReadSecond :: Int -> Array Int -> Array Int -> { changed :: Array Int, seen :: String }
pokeFirstReadSecond rounds written read
  | rounds > 0 = pokeFirstReadSecond (rounds - 1) written read
  | otherwise = { changed: poked, seen: show read }
      where
      poked = ST.run do
        cells <- STArray.thaw written
        _ <- STArray.poke 0 42 cells
        _ <- STArray.push 43 cells
        STArray.unsafeFreeze cells

main :: Effect Unit
main = do
  let numbers = Array.range 1 5
  let result = pokeFirstReadSecond 3 numbers numbers
  log result.seen
  log (show result.changed)
