module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM, tailRecM2)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- a step that is a named top-level function"
  log (show (sumBelow 100))
  log "-- the same named step run by two loops"
  log (show (sumBelow 10 + sumBelow 20))
  log "-- a step that a function passes on to tailRecM"
  log (show (ST.run (runWith (bounded 50) 3)))
  log "-- tailRecM2 over two arguments, filling an array"
  log (show (fibonacci 15))
  log "-- a step that is not known where tailRecM runs it"
  log (show (map (\limit -> ST.run (runWith (pick limit) 1)) [ 3, 30, 300 ]))

sumBelow :: Int -> Int
sumBelow limit = ST.run do
  total <- STRef.new 0
  tailRecM (addUpTo limit total) 0

addUpTo :: forall r. Int -> STRef.STRef r Int -> Int -> ST r (Step Int Int)
addUpTo limit total index
  | index >= limit = Done <$> STRef.read total
  | otherwise = do
      _ <- STRef.modify (_ + index) total
      pure (Loop (index + 1))

runWith :: forall r. (Int -> ST r (Step Int Int)) -> Int -> ST r Int
runWith step seed = tailRecM step seed

bounded :: forall r. Int -> Int -> ST r (Step Int Int)
bounded limit value = pure if value > limit then Done value else Loop (value * 2)

pick :: forall r. Int -> Int -> ST r (Step Int Int)
pick limit = foldl (\chosen candidate -> if limit > candidate then (\value -> pure if value > limit then Done (value + candidate) else Loop (value + candidate)) else chosen) (\value -> pure (Done value)) [ 1, 10, 100 ]

fibonacci :: Int -> Array Int
fibonacci count = ST.run do
  numbers <- STArray.new
  tailRecM2 (fill numbers) 0 1
  where
  fill :: forall r. STArray r Int -> Int -> Int -> ST r (Step { a :: Int, b :: Int } (Array Int))
  fill numbers previous current = do
    length <- STArray.push previous numbers
    if length >= count then Done <$> STArray.freeze numbers else pure (Loop { a: current, b: previous + current })
