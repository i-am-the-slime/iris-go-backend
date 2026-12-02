module Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Foldable (for_, sum)
import Effect (Effect)
import Effect.Console (log)

doubledFrom :: Int -> Int -> Array Int
doubledFrom low high = ST.run do
  array <- STArray.new
  ST.for low high \i -> void (STArray.push (i * 2) array)
  STArray.unsafeFreeze array

nextOfEach :: Array Int -> Array Int
nextOfEach xs = ST.run do
  array <- STArray.new
  ST.foreach xs \x -> void (STArray.push (x + 1) array)
  STArray.unsafeFreeze array

tripledAfter :: Array Int -> Int -> Array Int
tripledAfter start n = ST.run do
  array <- STArray.thaw start
  for_ (Array.range 1 n) \i -> do
    let tripled = i * 3
    void (STArray.push (tripled - 1) array)
  STArray.unsafeFreeze array

main :: Effect Unit
main = do
  let bounds = Array.range (-3) 9
  log (show (bounds <#> \n -> doubledFrom (n - 2) n))
  log (show (bounds <#> \n -> sum (doubledFrom n (n * 100))))
  log (show (bounds <#> \n -> sum (nextOfEach (Array.range 0 (n * 50)))))
  log (show (bounds <#> \n -> tripledAfter [ 7, 8 ] n))
  log (show (bounds <#> \n -> sum (tripledAfter [] (n * 70))))
