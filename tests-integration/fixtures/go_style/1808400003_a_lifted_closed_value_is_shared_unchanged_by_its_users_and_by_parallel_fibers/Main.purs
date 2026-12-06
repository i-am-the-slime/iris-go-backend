module Main where

import Prelude

import Control.Monad.ST as ST
import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Map as Map
import Data.String as String
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (delay, launchAff_)
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Ref as Ref

squares :: Int -> Array Int
squares n = map (\k -> k * k) (Array.range 1 n)

-- Each call appends to the same closed array, which stays as it was for the next call.
withExtra :: Int -> Array Int
withExtra extra = Array.snoc (squares 3) extra

-- A loop that starts from a closed array and appends to it as it goes.
growing :: Int -> Array Int -> Array Int
growing 0 done = done
growing n done = growing (n - 1) (Array.snoc done n)

startingFromSquares :: Int -> Array Int
startingFromSquares n = growing n (squares 2)

-- Writing into a thawed copy leaves the closed array alone.
withZeroAt :: Int -> Array Int
withZeroAt index = ST.run do
  array <- STArray.thaw (squares 4)
  _ <- STArray.poke index 0 array
  STArray.unsafeFreeze array

-- An array thawed without a copy is written in place, so it is made afresh at each call.
withNineAt :: Int -> Array Int
withNineAt index = ST.run do
  array <- STArray.unsafeThaw (squares 4)
  _ <- STArray.poke index 9 array
  STArray.unsafeFreeze array

-- Inserting into a closed map gives a new map each time.
withEntry :: Int -> Map.Map Int String
withEntry key = Map.insert key "new" (Map.fromFoldable (map (\k -> Tuple k (show k)) (squares 3)))

-- Fibers that work out the same closed value at once all see the one value.
described :: Int -> String
described n = String.joinWith "," (map show (squares 200)) <> "#" <> show n

main :: Effect Unit
main = do
  zero <- Ref.read =<< Ref.new 0
  log (show (map withExtra [ zero + 10, zero + 20 ]))
  log (show (map startingFromSquares [ zero + 2, zero + 3 ]))
  log (show (map withZeroAt [ zero, zero + 3 ]))
  log (show (map withNineAt [ zero, zero + 3 ]))
  log (show (map (\key -> Map.toUnfoldable (withEntry key) :: Array (Tuple Int String)) [ zero + 2, zero + 5 ]))
  launchAff_ do
    texts <- parTraverse (\n -> delay (Milliseconds 0.0) *> pure (described n)) (Array.range zero 63)
    liftEffect (log (show (Array.length (Array.nub (map (String.takeWhile (_ /= String.codePointFromChar '#')) texts)))))
    liftEffect (log (show (Array.nub (map (\text -> String.length text - String.length (show zero)) (Array.take 9 texts)))))
