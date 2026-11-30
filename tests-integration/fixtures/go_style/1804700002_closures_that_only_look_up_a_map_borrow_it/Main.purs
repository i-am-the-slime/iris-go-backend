module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.String.CodeUnits (toCharArray)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let codes = codeTable [ 'a', 'b', 'c', 'd' ]
  log "-- looked up by the closures of concatMap, filter and sortBy"
  log (show (toCharArray "abcabd" >>= \letter -> fromMaybe [] (Map.lookup letter codes)))
  log (show (Array.filter (\letter -> Map.member letter codes) (toCharArray "zebra")))
  log (show (Array.sortBy (comparing \letter -> Map.lookup letter codes) (toCharArray "dcab")))
  log (show (Map.size codes) <> " " <> show (Array.fromFoldable (Map.keys codes)))
  log "-- looked up by a fold's step that closes over it"
  log (show (foldl (spend codes) 0 (toCharArray "abba")))
  log (show (foldl (\total letter -> total + Array.length (fromMaybe [] (Map.lookup letter codes))) 0 (toCharArray "cdcd")))
  log "-- a fold's own map, whose step also reads the closed-over one"
  let seen = foldl (\counted letter -> Map.insertWith (+) letter (Array.length (fromMaybe [] (Map.lookup letter codes))) counted) Map.empty (toCharArray "abcdab")
  log (show (Map.toUnfoldable seen :: Array _) <> " " <> show (Map.lookup 'a' codes))
  let tallied = foldl (tally codes) Map.empty (toCharArray "dcbad")
  log (show (Map.toUnfoldable tallied :: Array _) <> " " <> show (Map.size codes))
  log "-- a loop that writes its map, and reads it in closures between the writes"
  log (show (Map.toUnfoldable (admit [ 3, 1, 4, 1, 5, 9, 2, 6 ]) :: Array _))

codeTable :: Array Char -> Map Char (Array Boolean)
codeTable letters = foldl (\table letter -> Map.insert letter (Array.replicate (Map.size table + 1) (Map.size table `mod` 2 == 0)) table) Map.empty letters

spend :: Map Char (Array Boolean) -> Int -> Char -> Int
spend codes total letter = total + Array.length (fromMaybe [] (Map.lookup letter codes))

tally :: Map Char (Array Boolean) -> Map Char Int -> Char -> Map Char Int
tally codes counted letter = Map.insertWith (+) letter (Array.length (fromMaybe [] (Map.lookup letter codes))) counted

-- | Admits an id when every smaller one already admitted is odd.
admit :: Array Int -> Map Int Int
admit = foldl step Map.empty
  where
  step admitted id = do
    let smaller = Array.filter (_ < id) (Array.fromFoldable (Map.keys admitted))
    if Array.all (\other -> Map.member other admitted && other `mod` 2 == 1) smaller then Map.insert id (Map.size admitted) admitted else admitted
