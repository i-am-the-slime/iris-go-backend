module Main where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

swapPairsUpTo :: forall h. Int -> STArray h Int -> ST h Unit
swapPairsUpTo size cells = do
  for_ (Array.range 0 (size - 2)) \position -> do
    left <- STArray.peek position cells
    right <- STArray.peek (position + 1) cells
    case left, right of
      Just a, Just b | a > b -> do
        void (STArray.poke position b cells)
        void (STArray.poke (position + 1) a cells)
      _, _ -> pure unit

bubblePass :: Array Int -> Array Int
bubblePass values = ST.run (STArray.withArray swapNeighbours values)
  where
  swapNeighbours :: forall h. STArray h Int -> ST h Unit
  swapNeighbours cells = do
    size <- STArray.length cells
    swapPairsUpTo size cells

main :: Effect Unit
main = for_ [ [], [ 4 ], [ 2, 1 ], [ 5, 3, 4, 1, 2 ] ] \values -> log (show (bubblePass values))
