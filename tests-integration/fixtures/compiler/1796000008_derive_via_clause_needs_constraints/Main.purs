module Main where

import Prelude

import Data.Monoid.Additive (Additive(..))

newtype Total a = Total a
  derive (Semigroup) via (Additive a)
