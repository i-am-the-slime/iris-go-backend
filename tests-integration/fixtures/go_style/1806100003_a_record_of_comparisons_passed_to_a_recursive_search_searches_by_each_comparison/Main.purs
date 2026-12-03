module Main where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Data.Ord (comparing)
import Effect (Effect)
import Effect.Console (log)

type Sorted r = { elements :: STArray r Int, order :: Int -> Int -> Ordering }

insertSorted :: forall r. Sorted r -> Int -> ST r Unit
insertSorted sorted element = do
  count <- STArray.length sorted.elements
  _ <- STArray.push element sorted.elements
  sink sorted count

sink :: forall r. Sorted r -> Int -> ST r Unit
sink sorted index
  | index <= 0 = pure unit
  | otherwise = do
      previous <- STArray.peek (index - 1) sorted.elements
      current <- STArray.peek index sorted.elements
      case previous, current of
        Just before, Just after | sorted.order after before == LT -> do
          _ <- STArray.poke (index - 1) after sorted.elements
          _ <- STArray.poke index before sorted.elements
          sink sorted (index - 1)
        _, _ -> pure unit

insertAll :: forall r. Sorted r -> Int -> Int -> ST r Unit
insertAll sorted index seed
  | index >= 12 = pure unit
  | otherwise = do
      insertSorted sorted (seed `mod` 50)
      insertAll sorted (index + 1) ((seed * 37 + 11) `mod` 101)

sortedBy :: (Int -> Int -> Ordering) -> Array Int
sortedBy order = ST.run do
  elements <- STArray.new
  insertAll { elements, order } 0 7
  STArray.unsafeFreeze elements

main :: Effect Unit
main = do
  log (show (sortedBy compare))
  log (show (sortedBy (flip compare)))
  log (show (sortedBy (comparing (_ `mod` 10))))
