module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Foldable (sum)
import Effect (Effect)
import Effect.Console (log)

pushThrough :: forall r. Int -> Int -> STArray.STArray r Int -> ST r Unit
pushThrough first last array = tailRecM step first
  where
  step i
    | i > last = pure (Done unit)
    | otherwise = do
        let square = i * i
        _ <- STArray.push (square - 3) array
        pure (Loop (i + 1))

pushBelow :: forall r. Int -> Int -> STArray.STArray r Int -> ST r Unit
pushBelow first end array = tailRecM step first
  where
  step i
    | end <= i = pure (Done unit)
    | otherwise = do
        _ <- STArray.push (-i) array
        pure (Loop (i + 1))

squares :: Int -> Int -> Array Int
squares first last = ST.run do
  array <- STArray.new
  pushThrough first last array
  STArray.unsafeFreeze array

both :: Int -> Int -> Array Int
both first last = ST.run do
  array <- STArray.thaw [ 100, 200 ]
  pushThrough first last array
  pushBelow first last array
  STArray.unsafeFreeze array

main :: Effect Unit
main = do
  let bounds = Array.range (-2) 9
  log (show (bounds <#> \last -> squares 1 last))
  log (show (bounds <#> \last -> both (last - 3) last))
  log (show (bounds <#> \last -> sum (squares (-last) (last * 100))))
  log (show (bounds <#> \last -> Array.length (both last (last * 333))))
