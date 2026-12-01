module Main where

import Prelude

import Data.Array as Array
import Data.Enum (fromEnum)
import Data.String.CodePoints as CodePoints
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)

checksum :: String -> Int
checksum = Array.foldl (\total point -> total + fromEnum point) 0 <<< CodePoints.toCodePointArray

halves :: Array String
halves = map (CodeUnits.fromCharArray <<< Array.singleton) (CodeUnits.toCharArray "😀")

main :: Effect Unit
main = do
  log (show (checksum (Array.foldl (<>) "" (Array.replicate 100 "ab"))))
  log (show (checksum (Array.foldl (<>) "" [ "", "é😀", "z", "a much longer part than eight bytes" ])))
  log (show (checksum (Array.foldl (<>) "" halves)))
  log (show (checksum (Array.foldl (<>) "" (Array.reverse halves))))
