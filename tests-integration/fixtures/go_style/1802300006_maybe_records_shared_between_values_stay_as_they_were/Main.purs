module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)

type Point = { x :: Int, y :: Int }

type Marker = { name :: String, anchor :: Maybe Point }

moved :: Int -> Marker -> Marker
moved by marker = marker { anchor = marker.anchor <#> \point -> point { x = point.x + by } }

nudged :: Maybe Point -> Maybe Point
nudged = case _ of
  Just point -> Just point { y = point.y + 1 }
  Nothing -> Nothing

main :: Effect Unit
main = do
  log "-- two markers share one anchor, and one of them moves"
  let anchor = Just { x: 1, y: 2 }
  let first = { name: "first", anchor }
  let second = { name: "second", anchor }
  let away = moved 10 first
  log (show [ away.anchor, first.anchor, second.anchor, anchor ])
  log "-- a row of anchors changed at one slot keeps the row it came from"
  let row = [ anchor, Nothing, Just { x: 3, y: 4 } ]
  let changed = fromMaybe row (Array.modifyAt 0 nudged row)
  log (show changed)
  log (show row)
  log "-- a fold that nudges an anchor leaves the anchor it started from"
  let folded = foldl (\current _ -> nudged current) anchor [ 1, 2, 3 ]
  log (show [ folded, anchor ])
