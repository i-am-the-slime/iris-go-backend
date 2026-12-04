module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sum)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Traversable (mapAccumL, traverse)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

-- | A seed drawn through a range by `mapAccumL`, as random streams are threaded by hand.
draws :: Int -> Int -> { accum :: Int, value :: Array Int }
draws seed count = mapAccumL (\state index -> { accum: (state * 31 + index) `mod` 1009, value: state + index }) seed (Array.range 1 count)

-- | Bounds that count down, as `range 5 1` does.
countdown :: Int -> Int -> { accum :: Int, value :: Array Int }
countdown from to = mapAccumL (\total index -> { accum: total + index, value: total * index }) 0 (Array.range from to)

-- | Called with a range by one caller and with an array of its own by another.
sumUp :: Array Int -> String
sumUp xs = do
  let drawn = mapAccumL (\state value -> { accum: state * 7 + value, value: show value <> ":" <> show state }) (Array.length xs) xs
  show (sum xs) <> " " <> show drawn.accum <> " " <> show drawn.value

main :: Effect Unit
main = do
  for_ [ 0, 1, 2, 7 ] \count -> log (show (draws 5 count))
  for_ [ 5 /\ 1, (-3) /\ 2, 4 /\ 4, 0 /\ (-4), (-2) /\ (-6) ] \(from /\ to) -> log (show (countdown from to))
  log (sumUp (Array.range 3 9))
  log (sumUp [ 100, 200 ])
  log (sumUp (Array.range 2 (-1)))
  log (show (foldlWithIndex (\index total value -> total + index * value) 0 (Array.range 10 4)))
  start <- Ref.new 2
  first <- Ref.read start
  let fixed = Array.range first (first + 4)
  Ref.write 40 start
  later <- Ref.read start
  results <- traverse (\value -> pure (value * later)) fixed
  log (show results <> " " <> show (Array.length fixed))
  log (show (mapAccumL (\total index -> { accum: total + index, value: index }) 0 (Array.range (-2) (-2))))
