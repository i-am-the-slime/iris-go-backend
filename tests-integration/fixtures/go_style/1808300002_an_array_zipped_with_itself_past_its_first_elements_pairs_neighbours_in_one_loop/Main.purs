module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (any, sum)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

type Point = { x :: Int, y :: Int }

type Route = { name :: String, points :: Array Point }

main :: Effect Unit
main = do
  log "-- each point paired with the next one, built and shown"
  log (show (map showSegment (segmentsOf square)))
  log "-- no pairs in an empty array or an array of one"
  log (show (Array.length (segmentsOf [])))
  log (show (Array.length (segmentsOf [ { x: 1, y: 1 } ])))
  log (show (map showSegment (segmentsOf [])))
  log "-- the length of a path, summed pair by pair"
  log (show (pathLength square))
  log (show (pathLength []))
  log "-- pairs of a field of a record"
  log (show (pathLength route.points))
  log (show (steps route))
  log "-- each element paired with the one two further on, and the other way round"
  log (show (Array.zipWith (-) numbers (Array.drop 2 numbers)))
  log (show (Array.zip (Array.drop 1 numbers) numbers))
  log (show (Array.zipWith (-) [ 7 ] (Array.drop 2 [ 7 ])))
  log "-- an array paired with another array past its first element"
  log (show (Array.zipWith (+) numbers (Array.drop 1 [ 100, 200, 300 ])))
  log "-- whether any step goes down"
  log (show (any (\(Tuple a b) -> b < a) (Array.zip numbers (Array.drop 1 numbers))))
  log (show (any (\(Tuple a b) -> b < a) (Array.zip [ 1, 2, 3 ] (Array.drop 1 [ 1, 2, 3 ]))))
  where
  square = [ { x: 0, y: 0 }, { x: 4, y: 0 }, { x: 4, y: 3 }, { x: 0, y: 3 }, { x: 0, y: 0 } ]
  route = { name: "zigzag", points: [ { x: 0, y: 0 }, { x: 2, y: 5 }, { x: 4, y: 1 } ] }
  numbers = [ 3, 1, 4, 1, 5, 9, 2, 6 ]

segmentsOf :: Array Point -> Array { a :: Point, b :: Point }
segmentsOf points = Array.zipWith (\a b -> { a, b }) points (Array.drop 1 points)

showSegment :: { a :: Point, b :: Point } -> String
showSegment { a, b } = show a.x <> "," <> show a.y <> "->" <> show b.x <> "," <> show b.y

pathLength :: Array Point -> Int
pathLength points = sum (map (\s -> abs (s.b.x - s.a.x) + abs (s.b.y - s.a.y)) (segmentsOf points))
  where
  abs n = if n < 0 then negate n else n

steps :: Route -> Array String
steps route = Array.zipWith (\a b -> route.name <> ":" <> show (b.x - a.x)) route.points (Array.drop 1 route.points)
