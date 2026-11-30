module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

type Pool = { members :: Map Int String, turnedAway :: Int }

admit :: Int -> Pool -> Either String Pool
admit visitor pool = do
  let joined = pool { members = Map.insert visitor ("visitor " <> show visitor) pool.members }
  if Map.size joined.members > 6 then Left "full" else Right joined

leave :: Int -> Pool -> Maybe Pool
leave visitor pool = do
  let left = Map.delete visitor pool.members
  if Map.size left == Map.size pool.members then Nothing else Just pool { members = left }

door :: Pool -> Int -> Pool
door pool visitor
  | visitor `mod` 3 == 0 = case leave (visitor / 3) pool of
      Nothing -> pool { turnedAway = pool.turnedAway + 1 }
      Just smaller -> smaller
  | otherwise = case admit visitor pool of
      Left _ -> pool { turnedAway = pool.turnedAway + 1 }
      Right larger -> larger

summary :: Pool -> String
summary pool = show (Map.toUnfoldable pool.members :: Array (Tuple Int String)) <> " turned away " <> show pool.turnedAway

main :: Effect Unit
main = do
  log (summary (foldl door { members: Map.empty, turnedAway: 0 } (Array.range 1 60)))
  log (summary (foldl door { members: Map.empty, turnedAway: 0 } (map (\i -> (i * 11) `mod` 29) (Array.range 1 3000))))
