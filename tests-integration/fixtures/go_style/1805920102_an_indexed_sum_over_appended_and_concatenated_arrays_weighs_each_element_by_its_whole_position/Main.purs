module Main where

import Prelude

import Data.Array as Array
import Data.FoldableWithIndex (foldlWithIndex)
import Effect (Effect)
import Effect.Console (log)

weightedConcat :: Array (Array Int) -> Int
weightedConcat parts =
  foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0 (Array.concat parts)

quarteredConcat :: Array (Array Int) -> Int
quarteredConcat parts =
  foldlWithIndex (\index total value -> total + (index `mod` 4) * value) 0 (Array.concat parts)

weightedAppend :: Array Int -> Array Int -> Int
weightedAppend xs ys =
  foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0 (xs <> ys)

offsetAppend :: Int -> Array Int -> Array Int -> Int
offsetAppend offset xs ys =
  foldlWithIndex (\index total value -> total + ((offset + index) `mod` 2) * value) 0 (xs <> ys)

main :: Effect Unit
main = do
  let parts = [ Array.range 1 9, Array.range 10 26, [ 100 ], Array.range 200 231, [], Array.range 300 302 ]
  log (show (weightedConcat parts))
  log (show (quarteredConcat parts))
  log (show (weightedAppend (Array.range 1 9) (Array.range 10 33)))
  log (show (weightedAppend (Array.range 1 16) (Array.range 17 40)))
  log (show (weightedAppend (Array.range 1 3) (Array.range 4 5)))
  log (show (offsetAppend 3 (Array.range 1 13) (Array.range 14 50)))
