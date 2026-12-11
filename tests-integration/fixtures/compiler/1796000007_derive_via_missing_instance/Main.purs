module Main where

import Prelude

import Data.Monoid.Additive (Additive(..))

newtype Label = Label String
  derive (Semigroup) via (Additive String)
