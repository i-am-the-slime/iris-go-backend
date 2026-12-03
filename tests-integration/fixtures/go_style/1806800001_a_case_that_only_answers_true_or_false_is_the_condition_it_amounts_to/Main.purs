module Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array (length, (..))
import Data.Array.ST as STArray
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (logShow)

data Color = Red | Black

data Tree = Leaf | Node Color Tree Int Tree

isRed :: Tree -> Boolean
isRed = case _ of
  Node Red _ _ _ -> true
  Node Black _ _ _ -> false
  Leaf -> false

paintBlack :: Tree -> Tree
paintBlack = case _ of
  Node _ left key right -> Node Black left key right
  Leaf -> Leaf

insert :: Int -> Tree -> Tree
insert key tree
  | isRed tree = paintBlack (Node Red tree key Leaf)
  | otherwise = Node Red Leaf key tree

depth :: Tree -> Int
depth = case _ of
  Leaf -> 0
  Node _ left _ right -> 1 + max (depth left) (depth right)

newtype Label = Label String

labels :: Array String -> Array Label
labels = map Label

prefixSums :: Array Int -> Array Int
prefixSums numbers = STArray.run do
  sums <- STArray.thaw numbers
  ST.for 1 (length numbers) \index -> do
    before <- fromMaybe 0 <$> STArray.peek (index - 1) sums
    void (STArray.modify index (_ + before) sums)
  pure sums

main :: Effect Unit
main = do
  logShow (depth (insert 3 (insert 2 (insert 1 Leaf))))
  logShow (length (labels [ "a", "b", "c" ]))
  logShow (prefixSums (1 .. 10))
  logShow (not (show 1 == ""))
