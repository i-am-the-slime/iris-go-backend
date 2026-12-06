module Main where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (sum)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- arrays that depend only on outer values, worked out once per outer value"
  log (show (mixed [ 1, 2, 3 ] [ 4, 5, 6, 7 ]))
  log (show (mixed [ 3, 1 ] [ 9, 2 ]))
  log (show (mixed [] [ 9, 2 ]))
  log (show (mixed [ 5 ] []))
  log "-- an array behind a guard is only worked out where the guard holds"
  log (show (guarded [ 1, 2, 3, 4 ] [ 9, 2 ]))
  log (show (guarded [ 1, 7 ] [ 9, 2, 5 ]))
  log "-- an array that depends on the element of the loop it is in stays in it"
  log (show (prefixes [ 3, 1, 2 ]))
  log "-- an array a loop fills for each outer element starts empty for each"
  log (show (offsetsBySide [ ports, Array.reverse ports ]))
  log "-- a running total starts afresh for each outer element"
  log (show (runningTotals [ 1, 2 ] [ 10, 20, 30 ]))
  where
  ports = map (\n -> { side: n `mod` 2, offset: 10 - n }) (Array.range 1 6)

mixed :: Array Int -> Array Int -> Int
mixed xs ys = sum do
  x <- xs
  y <- ys
  z <- Array.reverse ys
  w <- Array.sort xs
  guard (x + y < z + w)
  pure (x * y - z)

guarded :: Array Int -> Array Int -> Array Int
guarded xs ys = do
  x <- xs
  guard (x > 2)
  z <- Array.reverse ys
  pure (x * z)

prefixes :: Array Int -> Array Int
prefixes xs = do
  x <- xs
  y <- Array.take x (Array.reverse xs)
  pure (x * 10 + y)

runningTotals :: Array Int -> Array Int -> Array Int
runningTotals xs ys = do
  x <- xs
  total <- Array.scanl (+) x ys
  pure total

offsetsBySide :: Array (Array { side :: Int, offset :: Int }) -> Array Int
offsetsBySide groups = do
  ports <- groups
  side <- [ 1, 0 ]
  port <- Array.sortWith _.offset (Array.filter (\port -> port.side == side) ports)
  pure (side * 100 + port.offset)
