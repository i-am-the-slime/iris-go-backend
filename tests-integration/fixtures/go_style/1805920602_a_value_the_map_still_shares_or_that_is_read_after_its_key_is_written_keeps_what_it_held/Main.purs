module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe, fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

-- | Appends the round and marks the first element with it: written in place, an array that is
-- | still seen elsewhere would show the mark there.
bump :: Int -> Array Int -> Array Int
bump round values = fromMaybe values (Array.updateAt 0 round (Array.snoc values round))

-- | Marks the first element with the round, in place where the array is owned.
mark :: Int -> Array Int -> Array Int
mark round values = fromMaybe values (Array.updateAt 0 round values)

type Kept = { kept :: Array Int }

keepOldValue :: { entries :: Map Int Kept, seen :: Array (Array Int) } -> Int -> { entries :: Map Int Kept, seen :: Array (Array Int) }
keepOldValue state round = do
  let key = round `mod` 3
  let old = fromMaybe { kept: [ 0 ] } (Map.lookup key state.entries)
  { entries: Map.insert key { kept: bump round old.kept } state.entries, seen: Array.snoc state.seen old.kept }

type Defaulted = { defaulted :: Array Int }

startingValue :: Defaulted
startingValue = { defaulted: [ 0, 0 ] }

startFromConstant :: Map Int Defaulted -> Int -> Map Int Defaulted
startFromConstant entries round = do
  let key = round `mod` 3
  let old = fromMaybe startingValue (Map.lookup key entries)
  Map.insert key { defaulted: bump round old.defaulted } entries

type Twice = { twice :: Array Int }

storeTwice :: Map Int Twice -> Int -> Map Int Twice
storeTwice entries round = do
  let key = round `mod` 4
  let old = fromMaybe { twice: [ 0 ] } (Map.lookup key entries)
  let updated = { twice: mark round old.twice }
  if round `mod` 5 == 0 then Map.insert (key + 1) updated (Map.insert key updated entries)
  else Map.insert key updated entries

type Peeked = { peeked :: Array Int }

peekAndKeep :: { entries :: Map Int Peeked, carried :: Array (Maybe Peeked) } -> Int -> { entries :: Map Int Peeked, carried :: Array (Maybe Peeked) }
peekAndKeep { entries, carried } round = do
  let key = round `mod` 3
  let peeked = Map.lookup ((round + 1) `mod` 3) entries
  let old = fromMaybe { peeked: [ 0 ] } (Map.lookup key entries)
  { entries: Map.insert key { peeked: bump round old.peeked } entries, carried: Array.snoc carried peeked }

type Moved = { moved :: Array Int }

moveToNextKey :: Map Int Moved -> Int -> Map Int Moved
moveToNextKey entries round = do
  let key = round `mod` 3
  let old = fromMaybe { moved: [ 0 ] } (Map.lookup key entries)
  Map.insert ((key + 1) `mod` 3) { moved: mark round old.moved } entries

type Paired = { paired :: Array Int }

lookUpTwo :: Map Int Paired -> Int -> Map Int Paired
lookUpTwo entries round = do
  let first = round `mod` 3
  let second = (round * 2) `mod` 3
  let one = fromMaybe { paired: [ 0 ] } (Map.lookup first entries)
  let other = fromMaybe { paired: [ 0 ] } (Map.lookup second entries)
  Map.insert second { paired: mark (round + 100) other.paired } (Map.insert first { paired: mark round one.paired } entries)

type Versioned = { versioned :: Array Int }

keepOldMap :: (Map Int Versioned /\ Array (Map Int Versioned)) -> Int -> (Map Int Versioned /\ Array (Map Int Versioned))
keepOldMap (entries /\ versions) round = do
  let key = round `mod` 2
  let old = fromMaybe { versioned: [ 0 ] } (Map.lookup key entries)
  Map.insert key { versioned: bump round old.versioned } entries /\ Array.snoc versions entries

main :: Effect Unit
main = do
  let rounds = Array.range 1 9
  let kept = foldl keepOldValue { entries: Map.empty, seen: [] } rounds
  log ("kept: " <> show (Map.toUnfoldable kept.entries :: Array _) <> " seen: " <> show kept.seen)
  let defaulted = foldl startFromConstant Map.empty rounds
  log ("defaulted: " <> show (Map.toUnfoldable defaulted :: Array _) <> " constant: " <> show startingValue)
  log ("twice: " <> show (Map.toUnfoldable (foldl storeTwice Map.empty rounds) :: Array _))
  let peeked = foldl peekAndKeep { entries: Map.empty, carried: [] } rounds
  log ("peeked: " <> show (Map.toUnfoldable peeked.entries :: Array _) <> " carried: " <> show peeked.carried)
  log ("moved: " <> show (Map.toUnfoldable (foldl moveToNextKey Map.empty rounds) :: Array _))
  log ("paired: " <> show (Map.toUnfoldable (foldl lookUpTwo Map.empty rounds) :: Array _))
  let versioned /\ versions = foldl keepOldMap (Map.empty /\ []) rounds
  log ("versioned: " <> show (Map.toUnfoldable versioned :: Array _) <> " versions: " <> show (map (\version -> Map.toUnfoldable version :: Array _) versions))
