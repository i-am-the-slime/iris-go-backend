module Main where

import Prelude

import Data.Monoid.Additive (Additive(..))

newtype Score = Score Int
  derive (Semigroup) via (Additive b)

newtype Wrap a = Wrap (Array a)
  derive (Functor) via (Const a)

data Const a b = Const a

newtype Points = Points Int

derive via (Additive b) instance Semigroup Points
