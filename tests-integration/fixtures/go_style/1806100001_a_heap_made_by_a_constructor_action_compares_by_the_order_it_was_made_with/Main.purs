module Main where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

newtype Smallest r a = Smallest { elements :: STArray r a, order :: a -> a -> Ordering }

newOrd :: forall r a. Ord a => ST r (Smallest r a)
newOrd = newBy compare

newBy :: forall r a. (a -> a -> Ordering) -> ST r (Smallest r a)
newBy order = do
  elements <- STArray.new
  pure (Smallest { elements, order })

push :: forall r a. a -> Smallest r a -> ST r Unit
push element (Smallest smallest) = void (STArray.push element smallest.elements)

takeSmallest :: forall r a. Smallest r a -> ST r (Maybe a)
takeSmallest (Smallest smallest) = do
  elements <- STArray.freeze smallest.elements
  pure (foldl keepSmaller Nothing elements)
  where
  keepSmaller held candidate = case held of
    Just current | smallest.order current candidate /= GT -> Just current
    _ -> Just candidate

smallestOfTwo :: forall r. ST r (Array (Maybe Int))
smallestOfTwo = do
  first <- newOrd
  second <- newOrd
  push 5 first
  push 3 first
  push 9 first
  push 7 second
  a <- takeSmallest first
  b <- takeSmallest second
  pure [ a, b ]

largestString :: forall r. ST r (Maybe String)
largestString = do
  strings <- newBy (flip compare)
  push "pear" strings
  push "apple" strings
  push "zucchini" strings
  takeSmallest strings

main :: Effect Unit
main = do
  log (show (ST.run smallestOfTwo))
  log (show (ST.run largestString))
