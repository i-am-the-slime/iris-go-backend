module DeriveStrategyClauses where

newtype UserId = UserId Int
  derive newtype (Eq, Ord, Show)

newtype Score = Score Int
  derive (Semigroup, Monoid) via (Additive Int)
  derive (Eq)

newtype Wrap a = Wrap (Array a)
  derive (Functor) via Array

via :: Int
via = 1
