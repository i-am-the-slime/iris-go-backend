module Main where

import Prelude

import Data.Foldable (foldl)
import Data.List (List(..), (:))
import Data.List as List
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

data Tree = Leaf | Node Tree Int Tree

data Slot = Empty | Hole | Filled Int Slot

main :: Effect Unit
main = do
  log "-- a tree's leaf is nil, and every test for it compares with nil"
  log (show (toArray (foldl (flip insert) Leaf [ 5, 3, 8, 1, 4, 8 ])))
  log (show (depth (foldl (flip insert) Leaf [ 1, 2, 3, 4, 5 ])))
  log (show (member 4 (foldl (flip insert) Leaf [ 5, 3, 8 ])))
  log "-- a Maybe of a tree tells Just Leaf apart from Nothing"
  log (show (map depth (leftmostSubtree Leaf)))
  log (show (map depth (leftmostSubtree (insert 2 (insert 1 Leaf)))))
  log (show (map depth (subtreeAt 9 (insert 2 Leaf))))
  log (show (map depth (subtreeAt 2 (insert 2 Leaf))))
  log "-- a list's Nil is nil, so a list built front to back ends without one"
  log (show (List.toUnfoldable (map (_ * 2) (1 : 2 : 3 : Nil)) :: Array Int))
  log (show (List.length (List.filter (_ > 1) (1 : 2 : 3 : Nil))))
  log "-- of two nullaries the first is nil and the second a shared cell"
  log (showSlot (Filled 1 (Filled 2 Hole)))
  log (showSlot (Filled 1 Empty))
  log (showSlot Hole)
  log (show (holes [ Empty, Hole, Filled 3 Hole, Filled 4 Empty ]))

insert :: Int -> Tree -> Tree
insert x Leaf = Node Leaf x Leaf
insert x node@(Node left y right)
  | x < y = Node (insert x left) y right
  | x > y = Node left y (insert x right)
  | otherwise = node

member :: Int -> Tree -> Boolean
member _ Leaf = false
member x (Node left y right)
  | x < y = member x left
  | x > y = member x right
  | otherwise = true

depth :: Tree -> Int
depth Leaf = 0
depth (Node left _ right) = 1 + max (depth left) (depth right)

toArray :: Tree -> Array Int
toArray Leaf = []
toArray (Node left x right) = toArray left <> [ x ] <> toArray right

leftmostSubtree :: Tree -> Maybe Tree
leftmostSubtree Leaf = Nothing
leftmostSubtree (Node Leaf _ _) = Just Leaf
leftmostSubtree (Node left _ _) = leftmostSubtree left

subtreeAt :: Int -> Tree -> Maybe Tree
subtreeAt _ Leaf = Nothing
subtreeAt x node@(Node left y right)
  | x < y = subtreeAt x left
  | x > y = subtreeAt x right
  | otherwise = Just node

showSlot :: Slot -> String
showSlot Empty = "empty"
showSlot Hole = "hole"
showSlot (Filled n rest) = show n <> " then " <> showSlot rest

holes :: Array Slot -> Int
holes = foldl (\count slot -> count + endsInHole slot) 0
  where
  endsInHole Empty = 0
  endsInHole Hole = 1
  endsInHole (Filled _ rest) = endsInHole rest
