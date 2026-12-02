module Main where

import Prelude

import Data.Array as Array
import Data.Enum (enumFromTo)
import Data.FoldableWithIndex (foldlWithIndex)
import Effect (Effect)
import Effect.Console (log)

upTo :: Int -> Int
upTo n = foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0 (enumFromTo 1 n :: Array Int)

downFrom :: Int -> Int
downFrom n = foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0 (Array.range n (-3))

main :: Effect Unit
main = do
  let bounds = Array.range (-6) 9
  log (show (bounds <#> \k -> upTo (k * 1111 + k `mod` 3)))
  log (show (bounds <#> \k -> downFrom (k * 7)))
