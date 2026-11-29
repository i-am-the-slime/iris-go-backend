module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log, logShow)

type Walker = { position :: Int, trail :: Array Int, turns :: Int, best :: Int }

advance :: Int -> Walker -> Walker
advance distance walker
  | distance < 0 = walker { position = walker.position + distance, turns = walker.turns + 1 }
  | otherwise = walker { position = walker.position + distance, trail = Array.snoc walker.trail walker.position }

-- | Each step keeps the walker from before it, to compare it with the one after.
walk :: Array Int -> Walker -> Array String
walk distances start = go 0 start []
  where
  go index walker lines = case Array.index distances index of
    Just distance -> do
      let next = advance distance walker
      go (index + 1) next (Array.snoc lines (show walker.position <> "->" <> show next.position))
    Nothing -> lines

-- | The previous walker rides along the loop and is read after the next one is made.
furthest :: Array Int -> Walker -> Walker
furthest distances = go 0
  where
  go index walker = case Array.index distances index of
    Just distance -> do
      let next = advance distance walker
      if next.position < walker.position then go (index + 1) (next { best = max walker.best walker.position })
      else go (index + 1) next
    Nothing -> walker

main :: Effect Unit
main = do
  let start = { position: 0, trail: [], turns: 0, best: 0 }
  let moved = advance 3 start
  logShow [ start.position, moved.position ]
  logShow start.trail
  logShow moved.trail
  logShow (walk [ 2, -1, 4 ] start)
  let far = furthest [ 5, -2, 3, -7, 1 ] start
  log (show far.position <> " " <> show far.best <> " " <> show far.turns <> " " <> show far.trail)
  logShow start.position
