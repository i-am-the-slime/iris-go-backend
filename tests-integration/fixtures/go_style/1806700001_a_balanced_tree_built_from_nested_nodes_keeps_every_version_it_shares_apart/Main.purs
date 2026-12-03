module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console (log)

data Color = Red | Black

data Tree = Leaf | Node Color Tree Int Tree

insert :: Int -> Tree -> Tree
insert key tree = case insertAndRebalance key tree of
  Node Red left middle right -> Node Black left middle right
  balanced -> balanced

insertAndRebalance :: Int -> Tree -> Tree
insertAndRebalance key = case _ of
  Leaf -> Node Red Leaf key Leaf
  Node color left middle right
    | key < middle -> balance color (insertAndRebalance key left) middle right
    | key > middle -> balance color left middle (insertAndRebalance key right)
    | otherwise -> Node color left key right

balance :: Color -> Tree -> Int -> Tree -> Tree
balance Black (Node Red (Node Red a x b) y c) z d = Node Red (Node Black a x b) y (Node Black c z d)
balance Black (Node Red a x (Node Red b y c)) z d = Node Red (Node Black a x b) y (Node Black c z d)
balance Black a x (Node Red (Node Red b y c) z d) = Node Red (Node Black a x b) y (Node Black c z d)
balance Black a x (Node Red b y (Node Red c z d)) = Node Red (Node Black a x b) y (Node Black c z d)
balance color left middle right = Node color left middle right

keys :: Tree -> Array Int
keys = case _ of
  Leaf -> []
  Node _ left key right -> keys left <> [ key ] <> keys right

depth :: Tree -> Int
depth = case _ of
  Leaf -> 0
  Node _ left _ right -> 1 + max (depth left) (depth right)

versions :: Array Tree
versions = Array.scanl (flip insert) Leaf [ 5, 3, 8, 1, 4, 7, 9, 2, 6, 10, 0, 11 ]

main :: Effect Unit
main = for_ versions \tree -> log (show (keys tree) <> " depth " <> show (depth tree))
