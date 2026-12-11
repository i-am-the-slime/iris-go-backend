module Main where

import Prelude

import Data.Monoid.Additive (Additive(..))

newtype Score = Score Int
  derive (Semigroup) via (Additive)

newtype Box a = Box (Array a)
  derive (Functor) via (Array Int)
