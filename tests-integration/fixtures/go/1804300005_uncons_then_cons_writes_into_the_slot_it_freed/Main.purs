module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))

-- | Replaces the top of the stack by what it was plus one, a million times.
increment :: Int -> Array Int -> Array Int
increment times stack
  | times <= 0 = stack
  | otherwise = case Array.uncons stack of
      Just { head, tail } -> increment (times - 1) (Array.cons (head + 1) tail)
      Nothing -> increment (times - 1) [ 0 ]

main :: Array String
main = [ show (increment 1000000 [ 5, 6 ]), show (increment 3 []) ]
