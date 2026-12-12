module Main where

import Prelude

import Data.Foldable (fold)
import Data.Monoid.Additive (Additive(..))
import Data.Tuple (Tuple(..))

newtype Total a = Total a
  derive (Semigroup) via (Additive a)
  derive newtype (Show)

newtype Sum a = Sum a
  derive (Semigroup, Monoid) via (Additive a)
  derive newtype (Eq, Show)

newtype Wrap :: forall k. (k -> Type) -> k -> Type
newtype Wrap f a = Wrap (f a)
  derive newtype (Functor)

newtype Pair a b = Pair (Tuple a b)
  derive newtype (Eq, Show, Functor)

sumAll :: forall a. Semiring a => Array a -> a
sumAll values = case fold (map Sum values) of
  Sum total -> total

totals :: String
totals = show (Total 20 <> Total 22) <> " " <> show (Total 1.5 <> Total 2.0)

sums :: String
sums = show (sumAll [ 1, 2, 3 ]) <> " " <> show (mempty :: Sum Int) <> " " <> show (Sum "a")

sameSums :: Boolean
sameSums = Sum 1 <> Sum 2 == Sum 3

wrapped :: Array Int
wrapped = case map (_ + 1) (Wrap [ 1, 2 ]) of
  Wrap values -> values

pairs :: String
pairs = show (map show (Pair (Tuple 1 2))) <> " " <> show (Pair (Tuple 1 "a") == Pair (Tuple 1 "a"))
