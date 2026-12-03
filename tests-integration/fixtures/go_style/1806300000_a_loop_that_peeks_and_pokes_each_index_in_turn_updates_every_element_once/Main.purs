module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Array.ST.Partial as Unchecked
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (logShow)
import Partial.Unsafe (unsafePartial)

incrementFrom :: forall r. Int -> Int -> STArray.STArray r Int -> ST r Unit
incrementFrom start stop array = tailRecM step start
  where
  step index
    | index >= stop = pure (Done unit)
    | otherwise = do
        peeked <- STArray.peek index array
        case peeked of
          Just value -> do
            _ <- STArray.poke index (value + index) array
            pure (Loop (index + 1))
          Nothing -> pure (Done unit)

incremented :: Int -> Int -> Array Int -> Array Int
incremented start stop values = ST.run do
  array <- STArray.thaw values
  incrementFrom start stop array
  STArray.unsafeFreeze array

doubledUnchecked :: Array Int -> Array Int
doubledUnchecked values = ST.run do
  array <- STArray.thaw values
  count <- STArray.length array
  ST.for 0 count \index -> do
    value <- unsafePartial (Unchecked.peek index array)
    unsafePartial (Unchecked.poke index (value * 2) array)
  STArray.unsafeFreeze array

main :: Effect Unit
main = do
  logShow (incremented 0 10 (Array.range 1 10))
  logShow (incremented 0 7 (Array.range 1 10))
  logShow (incremented 3 100 (Array.range 1 10))
  logShow (incremented (-2) 5 (Array.range 1 10))
  logShow (incremented 9 10 (Array.range 1 10))
  logShow (incremented 0 3 [])
  logShow (doubledUnchecked (Array.range 1 11))
