module Main where

import Prelude

import Data.Foldable (fold)
import Data.Monoid.Additive (Additive(..))

newtype Sum a = Sum a
  derive (Monoid, Semigroup) via (Additive a)
  derive newtype (Show)

total :: String
total = show (fold [ Sum 1, Sum 2, Sum 3 ]) <> " " <> show (mempty :: Sum Number)
