module Main where

import Prelude

import Data.Array as A
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

type Segment = { spans :: Array Int, tokens :: Array Int }

stepCues :: Array Segment -> Array String
stepCues = A.concatMap \segment -> A.mapMaybe (\x -> if x > 1 then Just ("s" <> show x) else Nothing) segment.spans

-- A pipeline whose length is not known, with a mapWithIndex that counts the
-- positions of its own array, appended after another one.
tokenCues :: Array Segment -> Array String
tokenCues segments = A.concatMap (\r -> [ "t" <> show r.i, show r.t ]) indexed
  where
  indexed = A.mapWithIndex (\i t -> { i, t }) (A.concatMap _.tokens segments)

cues :: Array Segment -> Array String
cues segments = A.sortBy compare (stepCues segments <> tokenCues segments)

main :: Effect Unit
main = do
  let segments = [ { spans: [ 1, 2, 3 ], tokens: [ 4, 5 ] }, { spans: [], tokens: [ 6 ] } ]
  log (show (cues segments))
  log (show (cues []))
  log (show ([ "first" ] <> tokenCues segments))
  log (show (tokenCues segments <> [ "last" ]))
  log (show (A.snoc (A.filter (_ > 1) [ 3, 1, 2 ] # A.mapWithIndex (\i x -> i * 10 + x)) 0))
  log (show ([ 7 ] <> (A.filter (_ > 1) [ 3, 1, 2 ] # A.mapWithIndex (\i x -> i * 10 + x)) <> [ 8 ]))
  log (show (A.concat [ A.mapWithIndex (\i x -> i + x) [ 5, 5 ], A.concatMap (\x -> A.mapWithIndex (\i y -> i * 100 + y) [ x, x ]) [ 1, 2 ] ]))
