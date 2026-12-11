module Main where

import Prelude

import Data.Monoid.Additive (Additive(..))

newtype Score = Score Int
  derive (Monoid) via (Additive Int)
