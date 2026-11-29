module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, maximumBy, minimumBy)
import Data.Maybe (Maybe(..), maybe)
import Data.Ord (comparing)
import Effect (Effect)
import Effect.Console (log)

type Choice = { cost :: Int, split :: Int }

main :: Effect Unit
main = do
  log "-- the cheapest and the dearest choice, the later of equals winning a tie"
  log (showChoice (minimumBy (comparing _.cost) choices))
  log (showChoice (maximumBy (comparing _.cost) choices))
  log (showChoice (minimumBy (comparing _.cost) ([] :: Array Choice)))
  log "-- the cheapest choice of every run, as a dynamic programme asks for it"
  log (show (Array.range 1 6 <#> \length -> maybe 0 _.split (cheapestOf length)))
  log "-- a fold that keeps the first choice above a threshold, or nothing"
  log (showChoice (foldl (firstAbove 40) Nothing choices))
  log (showChoice (foldl (firstAbove 1000) Nothing choices))
  log "-- a fold that looks a choice up until it has one, and then raises its cost"
  log (showChoice (foldl raised Nothing (choices <#> \choice -> choice.cost - 20)))
  log "-- a fold that remembers its best so far after every step"
  log (show (bestSoFar choices <#> maybe (-1) _.split))
  log "-- a loop that gives up at the first choice that costs too much"
  log (showChoice (cheapestUnder 55 0 Nothing))
  log (showChoice (cheapestUnder 1000 0 Nothing))
  log "-- a loop that keeps a choice it looks up, or the one it had"
  log (showChoice (lastLookedUp 0 Nothing))
  log "-- the runner-up, which is the best until a better one comes"
  log (showPair (foldl runnerUp { best: Nothing, second: Nothing } choices))

choices :: Array Choice
choices =
  [ { cost: 50, split: 0 }
  , { cost: 30, split: 1 }
  , { cost: 70, split: 2 }
  , { cost: 30, split: 3 }
  , { cost: 70, split: 4 }
  , { cost: 45, split: 5 }
  ]

cheapestOf :: Int -> Maybe Choice
cheapestOf length = minimumBy (comparing _.cost) candidates
  where
  candidates = Array.range 0 (length - 1) <#> \split -> { cost: (split * 7 + length * 3) `mod` 11, split }

firstAbove :: Int -> Maybe Choice -> Choice -> Maybe Choice
firstAbove threshold found choice = case found of
  Just _ -> found
  Nothing
    | choice.cost > threshold -> Just choice
    | otherwise -> Nothing

raised :: Maybe Choice -> Int -> Maybe Choice
raised found limit = case found of
  Nothing -> Array.find (\choice -> choice.cost < limit) choices
  Just known -> Just known { cost = known.cost + limit }

bestSoFar :: Array Choice -> Array (Maybe Choice)
bestSoFar = _.remembered <<< foldl step { best: Nothing, remembered: [] }
  where
  step state choice = do
    let best = Just (maybe choice (\known -> if choice.cost < known.cost then choice else known) state.best)
    { best, remembered: Array.snoc state.remembered best }

cheapestUnder :: Int -> Int -> Maybe Choice -> Maybe Choice
cheapestUnder limit index best = case Array.index choices index of
  Nothing -> best
  Just choice
    | choice.cost > limit -> best
    | otherwise -> cheapestUnder limit (index + 1) (Just (maybe choice (cheaper choice) best))
  where
  cheaper choice known = if choice.cost < known.cost then choice else known

lastLookedUp :: Int -> Maybe Choice -> Maybe Choice
lastLookedUp index kept = case Array.index choices index of
  Nothing -> kept
  Just choice
    | choice.cost > 60 -> lastLookedUp (index + 1) (Array.find (\other -> other.cost < choice.cost - 30) choices)
    | choice.cost < 35 -> lastLookedUp (index + 1) (Just choice { split = choice.split * 10 })
    | otherwise -> lastLookedUp (index + 1) kept

runnerUp :: { best :: Maybe Choice, second :: Maybe Choice } -> Choice -> { best :: Maybe Choice, second :: Maybe Choice }
runnerUp state choice = case state.best of
  Nothing -> { best: Just choice, second: Nothing }
  Just best
    | choice.cost > best.cost -> { best: Just choice, second: state.best }
    | otherwise -> state { second = Just (maybe choice (\second -> if choice.cost > second.cost then choice else second) state.second) }

showChoice :: Maybe Choice -> String
showChoice = maybe "none" \choice -> show choice.cost <> " at " <> show choice.split

showPair :: { best :: Maybe Choice, second :: Maybe Choice } -> String
showPair { best, second } = showChoice best <> ", then " <> showChoice second
