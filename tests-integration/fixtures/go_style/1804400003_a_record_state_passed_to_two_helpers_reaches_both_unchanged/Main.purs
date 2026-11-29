module Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Console (logShow)

type Tally = { total :: Int, count :: Int, seen :: Array Int, largest :: Int }

record :: Int -> Tally -> Tally
record value tally = tally { total = tally.total + value, count = tally.count + 1, seen = Array.snoc tally.seen value }

widen :: Int -> Tally -> Tally
widen value tally = tally { largest = max tally.largest value }

-- | Both helpers start from the same tally; each must see it as it was.
both :: Int -> Tally -> Tally
both value tally = do
  let recorded = record value tally
  let widened = widen (value * 2) tally
  recorded { largest = widened.largest + tally.count }

loop :: Int -> Tally -> Tally
loop n tally
  | n <= 0 = tally
  | otherwise = loop (n - 1) (both n tally)

-- | A step whose other argument reads the state it updates.
average :: Tally -> Int
average tally = if tally.count == 0 then 0 else tally.total / tally.count

shifted :: Int -> Tally -> Tally
shifted n tally
  | n <= 0 = tally
  | otherwise = shifted (n - 1) (record (average tally + n) tally)

main :: Effect Unit
main = do
  let start = { total: 0, count: 0, seen: [], largest: 0 }
  let done = loop 5 start
  logShow [ done.total, done.count, done.largest ]
  logShow done.seen
  let other = shifted 4 (record 10 start)
  logShow [ other.total, other.count ]
  logShow other.seen
  logShow start.seen
