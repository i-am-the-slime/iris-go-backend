module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

data Phase = Queued | Running | Done

derive instance Eq Phase
derive instance Ord Phase

instance Show Phase where
  show = case _ of
    Queued -> "queued"
    Running -> "running"
    Done -> "done"

versions :: Int -> Array (Map Int Int)
versions count = Array.scanl (\table n -> Map.insertWith (+) (n `mod` 5) n table) Map.empty (Array.range 1 count)

phases :: Map Phase Int
phases = Map.fromFoldable [ Queued /\ 3, Running /\ 1 ]

main :: Effect Unit
main = do
  let base = Map.fromFoldable (map (\n -> n /\ (n * n)) (Array.range 0 9))
  let changed = Map.insert 4 0 (Map.delete 7 base)
  let grown = Map.insert 100000 1 changed
  log ("base: " <> show (Map.toUnfoldable base :: Array (Int /\ Int)))
  log ("changed: " <> show (Map.toUnfoldable changed :: Array (Int /\ Int)))
  log ("grown: " <> show (Map.size grown) <> " " <> show (Map.lookup 100000 grown) <> " " <> show (Map.lookup 100000 changed))
  for_ (versions 6) \version -> log ("version: " <> show (Map.toUnfoldable version :: Array (Int /\ Int)))
  let advanced = Map.insertWith (+) Done 1 (Map.update (\count -> if count > 1 then Just (count - 1) else Nothing) Running (Map.insertWith (+) Running 1 phases))
  log ("phases: " <> show (Map.toUnfoldable phases :: Array (Phase /\ Int)))
  log ("advanced: " <> show (Map.toUnfoldable advanced :: Array (Phase /\ Int)))
  let tallies = foldl (\acc table -> acc <> [ Map.insertWith (+) Queued 10 table ]) [] [ phases, advanced ]
  for_ tallies \tally -> log ("tally: " <> show (Map.toUnfoldable tally :: Array (Phase /\ Int)))
  log ("phases again: " <> show (Map.toUnfoldable phases :: Array (Phase /\ Int)))
  let built = foldl (\table n -> Map.insert n (n * 3) table) Map.empty (Array.range 0 50)
  let left = Map.insert 3 (-3) built
  let right = Map.delete 3 (Map.insert 60 60 built)
  log ("built 3: " <> show (Map.lookup 3 built) <> ", left 3: " <> show (Map.lookup 3 left) <> ", right 3: " <> show (Map.lookup 3 right))
  log ("sizes: " <> show [ Map.size built, Map.size left, Map.size right ])
  let counted = foldl (\table n -> Map.insertWith (+) (if n `mod` 3 == 0 then Done else Queued) 1 table) Map.empty (Array.range 1 30)
  let bumped = Map.insertWith (+) Running 5 counted
  log ("counted: " <> show (Map.toUnfoldable counted :: Array (Phase /\ Int)) <> ", bumped: " <> show (Map.toUnfoldable bumped :: Array (Phase /\ Int)))
