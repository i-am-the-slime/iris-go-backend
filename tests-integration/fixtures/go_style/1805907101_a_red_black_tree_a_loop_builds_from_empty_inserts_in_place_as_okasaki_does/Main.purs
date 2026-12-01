module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

data Color = Red | Black

data Tree = Leaf | Node Color Tree Int Tree

balance :: Color -> Tree -> Int -> Tree -> Tree
balance Black (Node Red (Node Red a x b) y c) z d = Node Red (Node Black a x b) y (Node Black c z d)
balance Black (Node Red a x (Node Red b y c)) z d = Node Red (Node Black a x b) y (Node Black c z d)
balance Black a x (Node Red (Node Red b y c) z d) = Node Red (Node Black a x b) y (Node Black c z d)
balance Black a x (Node Red b y (Node Red c z d)) = Node Red (Node Black a x b) y (Node Black c z d)
balance color a x b = Node color a x b

ins :: Int -> Tree -> Tree
ins x Leaf = Node Red Leaf x Leaf
ins x (Node color a y b)
  | x < y = balance color (ins x a) y b
  | x > y = balance color a y (ins x b)
  | otherwise = Node color a y b

insert :: Int -> Tree -> Tree
insert x t = case ins x t of
  Node _ a y b -> Node Black a y b
  Leaf -> Leaf

downFrom :: Int -> Tree -> Tree
downFrom 0 acc = acc
downFrom n acc = downFrom (n - 1) (insert n acc)

scattered :: Array Int -> Int -> Tree -> Tree
scattered keys at acc = case Array.index keys at of
  Just key -> scattered keys (at + 1) (insert key acc)
  Nothing -> acc

depth :: Tree -> Int
depth Leaf = 0
depth (Node _ a _ b) = 1 + max (depth a) (depth b)

blackHeight :: Tree -> Int
blackHeight Leaf = 1
blackHeight (Node c a _ _) = blackHeight a + case c of
  Black -> 1
  Red -> 0

keys :: Tree -> Array Int
keys Leaf = []
keys (Node _ a x b) = keys a <> [ x ] <> keys b

colours :: Tree -> String
colours Leaf = "."
colours (Node c a x b) = "(" <> colours a <> show x <> (case c of
  Red -> "r"
  Black -> "b") <> colours b <> ")"

main :: Effect Unit
main = do
  let down = downFrom 2000 Leaf
  log (show (depth down) <> " " <> show (blackHeight down) <> " " <> show (Array.length (keys down)))
  log (colours (downFrom 12 Leaf))
  let mixed = Array.mapWithIndex (\i _ -> (i * 7919) `mod` 1009) (Array.replicate 3000 unit)
  let tree = scattered mixed 0 Leaf
  log (show (depth tree) <> " " <> show (blackHeight tree) <> " " <> show (keys tree == Array.sort (Array.nub mixed)))
  log (colours (scattered [ 5, 3, 9, 3, 1, 7, 2, 8, 5, 6, 4 ] 0 Leaf))
