module Main where

import Prelude

import Data.Array as Array
import Data.Tuple (Tuple)
import Data.Tuple.Nested ((/\))

main :: Array Int -> Tuple (Array Int) (Array Int)
main numbers = Array.takeWhile (_ < 500) numbers /\ Array.dropWhile (_ < 500) numbers
