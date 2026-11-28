module Main where

import Prelude

import Data.String.CodeUnits as String
import Data.Tuple (Tuple)
import Data.Tuple.Nested ((/\))

main :: String -> Tuple String String
main text = String.takeWhile (_ /= ' ') text /\ String.dropWhile (_ /= ' ') text
