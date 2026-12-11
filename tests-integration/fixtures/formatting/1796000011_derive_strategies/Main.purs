module Main where

import Prelude
import Data.Monoid.Additive (Additive(..))

newtype UserId = UserId Int
  derive   newtype   (Eq,Ord,   Show)

newtype Score = Score Int
  derive (Semigroup, Monoid)   via   (Additive Int)

newtype Points = Points Int

derive   via (Additive Int)   instance   Semigroup Points

newtype Wrap a = Wrap (Array a)
  derive newtype (Semigroup, Monoid, Functor, Apply, Applicative, Bind, Monad, Foldable, Traversable)
  derive (Eq) via (Array a)
