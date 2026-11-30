module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- every ninth version of an array, kept in a list while the loop updates on"
  let final /\ history = foldl keepInList (Array.replicate 6 0 /\ Nil) (Array.range 1 40)
  for_ history \a -> log (show a)
  log (show final)
  log "-- one version of an array, kept in a Maybe while the loop modifies on"
  let inMaybe = foldl keepInMaybe { a: Array.replicate 4 0, saved: Nothing } (Array.range 1 30)
  log (show inMaybe.saved <> " " <> show inMaybe.a)
  log "-- one version of an array, kept in a record field while the loop appends on"
  let inRecord = foldl keepInRecord { a: [], saved: [] } (Array.range 1 30)
  log (show inRecord.saved <> " " <> show inRecord.a)
  where
  keepInList (a /\ history) i = do
    let next = fromMaybe a (Array.updateAt (i `mod` 6) i a)
    next /\ (if i `mod` 9 == 0 then next : history else history)
  keepInMaybe { a, saved } i = do
    let next = fromMaybe a (Array.modifyAt (i `mod` 4) (_ + i) a)
    { a: next, saved: if i == 13 then Just next else saved }
  keepInRecord { a, saved } i = do
    let next = Array.snoc a i
    { a: next, saved: if i == 7 then next else saved }
