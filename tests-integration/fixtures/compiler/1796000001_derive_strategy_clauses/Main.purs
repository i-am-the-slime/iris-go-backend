module Main where

import Prelude

import Data.Monoid.Additive (Additive(..))
import Data.Monoid.Multiplicative (Multiplicative(..))
import Data.Newtype (class Newtype, unwrap)

newtype UserId = UserId Int
  derive newtype (Eq, Ord, Show)

newtype Score = Score Int
  derive (Semigroup, Monoid) via (Additive Int)
  derive newtype (Show)

newtype Factor = Factor Int
  derive (Semigroup, Monoid) via (Multiplicative Int)
  derive newtype (Show)

newtype Wrap a = Wrap (Array a)
  derive newtype (Semigroup, Monoid, Functor)
  derive (Newtype)

newtype Total a = Total a

derive via (Additive a) instance Semiring a => Semigroup (Total a)

derive via (Multiplicative Int) instance Semigroup UserId

total :: String
total = show (Score 1 <> Score 2 <> mempty)

product :: String
product = show (Factor 3 <> Factor 4 <> mempty)

wrapped :: Array Int
wrapped = unwrap (map (_ + 1) (Wrap [ 1 ] <> Wrap [ 2 ] <> mempty))

summed :: Int
summed = case Total 20 <> Total 22 of
  Total value -> value

users :: String
users = show (UserId 6 <> UserId 7)

sameUser :: Boolean
sameUser = UserId 1 == UserId 1 && UserId 1 < UserId 2
