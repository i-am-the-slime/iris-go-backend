module Main where

import Prelude

data Colour = Red | Green
  derive newtype (Show)
