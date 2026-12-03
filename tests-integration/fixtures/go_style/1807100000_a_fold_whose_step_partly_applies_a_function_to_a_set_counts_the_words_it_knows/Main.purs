module Main where

import Prelude

import Data.Foldable (foldl)
import Data.Set (Set)
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)

type Counts = { known :: Int, unknown :: Int }

main :: Effect Unit
main = do
  let dictionary = Set.fromFoldable [ "cat", "cot", "dog", "dot", "cog" ]
  let counted = foldl (countKnown dictionary) { known: 0, unknown: 0 } [ "cat", "cut", "dog", "dig", "cog" ]
  log ("known: " <> show counted.known <> ", unknown: " <> show counted.unknown)
  log ("still knows dot: " <> show (Set.member "dot" dictionary))

countKnown :: Set String -> Counts -> String -> Counts
countKnown dictionary counts word
  | Set.member word dictionary = counts { known = counts.known + 1 }
  | otherwise = counts { unknown = counts.unknown + 1 }
