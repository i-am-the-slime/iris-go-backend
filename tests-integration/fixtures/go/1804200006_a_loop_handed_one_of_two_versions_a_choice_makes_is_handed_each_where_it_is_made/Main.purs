module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))

type Lines = { urgent :: Map Int Int, usual :: Map Int Int, served :: Int }

main :: Int
main = (serveAll (foldl arrive { urgent: Map.empty, usual: Map.empty, served: 0 } (Array.range 1 30))).served

arrive :: Lines -> Int -> Lines
arrive lines number
  | number `mod` 5 == 0 = lines { urgent = Map.insert number number lines.urgent }
  | otherwise = lines { usual = Map.insert number number lines.usual }

serveAll :: Lines -> Lines
serveAll lines = case nextOne lines of
  Just (served /\ rest) -> serveAll rest { served = rest.served + served }
  _ -> lines

nextOne :: Lines -> Maybe (Int /\ Lines)
nextOne lines = case Map.findMin lines.urgent, Map.findMin lines.usual of
  Just urgent, _ -> Just (urgent.value /\ lines { urgent = Map.delete urgent.key lines.urgent })
  Nothing, Just usual -> Just (usual.value /\ lines { usual = Map.delete usual.key lines.usual })
  Nothing, Nothing -> Nothing
