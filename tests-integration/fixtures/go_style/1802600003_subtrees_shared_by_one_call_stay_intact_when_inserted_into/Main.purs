module Main where

import Prelude

import Effect (Effect)
import Effect.Console (log)

data Tree = Leaf | Node Tree Int Tree

copy :: Tree -> Tree
copy = case _ of
  Leaf -> Leaf
  Node left value right -> Node (copy left) value (copy right)

mirrored :: Int -> Tree -> Tree
mirrored value half = Node (copy half) value (copy half)

insert :: Int -> Tree -> Tree
insert value = case _ of
  Leaf -> Node Leaf value Leaf
  Node left key right
    | value < key -> Node (insert value left) key right
    | otherwise -> Node left key (insert value right)

inOrder :: Tree -> Array Int
inOrder = case _ of
  Leaf -> []
  Node left value right -> inOrder left <> [ value ] <> inOrder right

grown :: Int -> Tree
grown size
  | size <= 0 = Leaf
  | otherwise = Node Leaf size (grown (size - 1))

insertedIntoMirrored :: Int -> Int -> Array Int
insertedIntoMirrored value size = do
  let half = grown size
  inOrder (insert value (Node (copy half) 10 (copy half)))

main :: Effect Unit
main = do
  log "-- both halves copied from the same tree"
  log (show (inOrder (mirrored 5 seed)))
  log "-- inserted into on the left, the right half keeps what it had"
  log (show (inOrder (insert 0 (mirrored 5 seed))))
  log "-- inserted into on the right, the left half keeps what it had"
  log (show (inOrder (insert 9 (mirrored 5 seed))))
  log "-- the tree both were copied from"
  log (show (inOrder seed))
  log "-- halves copied from a tree bound to a local"
  log (show (insertedIntoMirrored 0 3))
  log (show (insertedIntoMirrored 20 3))
  where
  seed = Node (Node Leaf 1 Leaf) 2 (Node Leaf 3 Leaf)
