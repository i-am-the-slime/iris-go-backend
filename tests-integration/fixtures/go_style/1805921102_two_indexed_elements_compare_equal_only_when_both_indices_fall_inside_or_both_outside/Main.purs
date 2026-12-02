module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console (log)

commonRun :: Array String -> Array String -> Int -> Int -> Int
commonRun before after start shift = follow start
  where
  n = Array.length before
  m = Array.length after
  follow x
    | x < n && x - shift < m && Array.index before x == Array.index after (x - shift) = follow (x + 1)
    | otherwise = x

sameAt :: Array String -> Array String -> Int -> Int -> Boolean
sameAt before after x y = Array.index before x == Array.index after y

main :: Effect Unit
main = do
  let before = [ "a", "b", "c", "d", "e" ]
  let after = [ "x", "a", "b", "c", "z", "e" ]
  for_ [ 0, 1, 2, 3, 4, 5 ] \start ->
    for_ [ -1, 0, 1 ] \shift ->
      log (show start <> " " <> show shift <> " " <> show (commonRun before after start shift))
  log (show (commonRun before after (-2) (-1)))
  for_ [ -1, 0, 4, 5, 6 ] \x ->
    for_ [ -1, 0, 5, 6 ] \y ->
      log (show x <> "," <> show y <> " " <> show (sameAt before after x y))
