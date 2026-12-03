module Main where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as Unchecked
import Effect (Effect)
import Effect.Console (log)
import Partial.Unsafe (unsafePartial)

pointAtRoot :: forall r. STArray r Int -> Int -> Int -> ST r Unit
pointAtRoot parents root index = do
  parent <- unsafePartial (Unchecked.peek index parents)
  if parent == root then pure unit
  else do
    unsafePartial (Unchecked.poke index root parents)
    pointAtRoot parents root parent

appendDown :: forall r. STArray r Int -> Int -> ST r Unit
appendDown elements count =
  if count <= 0 then pure unit
  else do
    _ <- STArray.push count elements
    appendDown elements (count - 1)

main :: Effect Unit
main = do
  log (show (ST.run compressed))
  log (show (ST.run grown))
  where
  compressed :: forall r. ST r (Array Int)
  compressed = do
    parents <- STArray.unsafeThaw [ 0, 0, 1, 2, 3, 4 ]
    pointAtRoot parents 0 5
    STArray.unsafeFreeze parents
  grown :: forall r. ST r (Array Int)
  grown = do
    elements <- STArray.new
    appendDown elements 4
    appendDown elements 2
    STArray.unsafeFreeze elements
