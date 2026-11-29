module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.HashMap (HashMap)
import Data.HashMap as HashMap
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

type Stock = { count :: Int, shelf :: String }

main :: Effect Unit
main = do
  let before = HashMap.fromArray [ "apple" /\ { count: 3, shelf: "a1" }, "pear" /\ { count: 0, shelf: "b2" } ]
  let after = HashMap.insert "plum" { count: 7, shelf: "c3" } (HashMap.delete "pear" before)
  log "-- fromMaybe takes the default only for a missing key"
  for_ [ "apple", "pear", "plum" ] \fruit ->
    log (fruit <> ": " <> show (countIn before fruit) <> " then " <> show (countIn after fruit))
  log "-- a case over a lookup binds the value or takes the other branch"
  for_ [ "apple", "pear", "plum" ] \fruit ->
    log (fruit <> ": " <> describe fruit before <> " then " <> describe fruit after)
  log "-- member and isJust only ask whether the key is there"
  for_ [ "apple", "pear", "plum" ] \fruit ->
    log (fruit <> ": " <> show (HashMap.member fruit before) <> " " <> show (isJust (HashMap.lookup fruit after)))
  log "-- a lookup kept as a Maybe is still one"
  log (show (HashMap.lookup "plum" after <#> _.shelf) <> " " <> show (HashMap.lookup "plum" before <#> _.shelf))
  log "-- an Int-keyed map counts by looking up the running total"
  let tallies = foldl tally HashMap.empty [ 3, 1, 3, 2, 3, 1 ]
  log (show (Array.sort (HashMap.toArrayBy (\key count -> key /\ count) tallies)))
  log (show (fromMaybe 0 (HashMap.lookup 3 tallies)) <> " " <> show (fromMaybe 0 (HashMap.lookup 9 tallies)))
  where
  countIn stock fruit = (fromMaybe { count: -1, shelf: "" } (HashMap.lookup fruit stock)).count
  tally counts number = HashMap.insert number (fromMaybe 0 (HashMap.lookup number counts) + 1) counts

describe :: String -> HashMap String Stock -> String
describe fruit stock = case HashMap.lookup fruit stock of
  Just { count, shelf } | count > 0 -> show count <> " on " <> shelf
  Just { shelf } -> "none on " <> shelf
  Nothing -> "not stocked"
