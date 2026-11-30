module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.List (List(..), (:))
import Effect (Effect)
import Effect.Console (log)

type Tally = { seen :: Int, total :: Int, last :: Int }

main :: Effect Unit
main = do
  log "-- every seventh version of a record, kept in a list while the loop updates it"
  let done = foldl step { tally: { seen: 0, total: 0, last: 0 }, history: Nil } (Array.range 1 40)
  for_ done.history \tally -> log (show tally)
  log (show done.tally)
  where
  step { tally, history } i = do
    let next = tally { seen = tally.seen + 1, total = tally.total + i, last = i }
    { tally: next, history: if i `mod` 7 == 0 then next : history else history }
