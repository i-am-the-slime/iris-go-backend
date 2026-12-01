module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)

upTo :: Int -> Int -> Array Int
upTo first last = unfoldr (\i -> if i > last then Nothing else Just (Tuple i (i + 1))) first

upToFlipped :: Int -> Int -> Array Int
upToFlipped first last = unfoldr (\i -> if i <= last then Just (Tuple i (1 + i)) else Nothing) first

upToTen :: Int -> Array Int
upToTen first = unfoldr (\i -> if 10 < i then Nothing else Just (Tuple i (i + 1))) first

byTwos :: Int -> Int -> Array Int
byTwos first last = unfoldr (\i -> if i > last then Nothing else Just (Tuple i (i + 2))) first

weighted :: Array Int -> Int
weighted = foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0

main :: Effect Unit
main = do
  log (show (weighted (upTo 1 10000)))
  log (show (weighted (upTo 5 4)))
  log (show (weighted (upTo 7 7)))
  log (show (sum (upTo (-3) 3)))
  log (show (sum (upToFlipped 1 100)))
  log (show (sum (upToFlipped 3 1)))
  log (show (sum (upToTen 4)))
  log (show (sum (upToTen 11)))
  log (show (sum (byTwos 1 9)))
  log (show (Array.length (upTo 1 37)))
  log (show (upTo 2 6))
