module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref as Ref

data Tree = Leaf | Node Tree Int Tree

insert :: Int -> Tree -> Tree
insert new = case _ of
  Leaf -> Node Leaf new Leaf
  Node left key right -> case compare new key of
    LT -> Node (insert new left) key right
    GT -> Node left key (insert new right)
    EQ -> Node left new right

size :: Tree -> Int
size = case _ of
  Leaf -> 0
  Node left _ right -> size left + 1 + size right

validate :: Int -> Maybe Int
validate n = do
  let problem = Nothing
  if n < 1 then problem
  else if n > 100 then problem
  else Just n

describe :: Array Int -> Int -> String
describe shelf id =
  case Array.find (eq id) shelf of
    Just found -> "found " <> show found
    Nothing -> "missing"

main :: Effect Unit
main = do
  start <- Ref.new 3
  key <- Ref.read start
  when (size (insert key (insert 1 (insert 5 Leaf))) /= 3) do
    throw "the tree is wrong"
  when (validate (key * 10) /= Just 30) do
    throw "the validation is wrong"
  when (describe [ 1, key ] 3 /= "found 3") do
    throw "the description is wrong"
