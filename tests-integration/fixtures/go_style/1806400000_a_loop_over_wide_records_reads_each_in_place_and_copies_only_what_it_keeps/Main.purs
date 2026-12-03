module Main where

import Prelude

import Data.Array (filter, foldl, length, modifyAt, sortBy)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Int (toNumber)
import Effect (Effect)
import Effect.Console (log, logShow)

type Span =
  { start :: Number
  , end :: Number
  , fromX :: Number
  , fromY :: Number
  , toX :: Number
  , toY :: Number
  , label :: String
  }

spanAt :: Int -> Span
spanAt index = do
  let at = toNumber index
  { start: at, end: at + 2.5, fromX: at * 3.0, fromY: 1.0 - at, toX: at * at, toY: at / 2.0, label: "span " <> show index }

spans :: Array Span
spans = map spanAt [ 0, 1, 2, 3, 4, 5, 6, 7 ]

activeAt :: Number -> Array Span -> Array Span
activeAt t = filter \span -> span.start <= t && t < span.end

latestEndedBy :: Number -> Array Span -> Maybe Span
latestEndedBy t = foldl keepLater Nothing
  where
  keepLater found span
    | span.end > t = found
    | otherwise = case found of
        Just latest | latest.end >= span.end -> found
        _ -> Just span

travelled :: Array Span -> Number
travelled = foldl (\total span -> total + (span.toX - span.fromX) + (span.toY - span.fromY)) 0.0

scalers :: Array Span -> Array (Number -> Number)
scalers = map \span -> \by -> span.fromX * by + span.toY

describe :: Span -> String
describe span = span.label <> " " <> show span.start <> ".." <> show span.end

main :: Effect Unit
main = do
  let active = activeAt 4.0 spans
  log (show (length active) <> " active")
  logShow (map describe active)
  let moved = fromMaybe active (modifyAt 0 (_ { label = "moved" }) active)
  logShow (map describe moved)
  logShow (map describe active)
  log (fromMaybe "none" (describe <$> latestEndedBy 6.0 spans))
  logShow (travelled spans)
  logShow (map (_ $ 2.0) (scalers spans))
  logShow (map describe (sortBy (comparing _.toY) spans))
