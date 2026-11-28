module Main where

import Prelude

import Data.Array as Array
import Data.Monoid (power)
import Data.String (joinWith)
import Data.Tuple.Nested (type (/\), (/\))

data Tree
  = Leaf String
  | Branch (Array Tree)
  | Record (Array (String /\ Tree))

compact :: Tree -> String
compact = case _ of
  Leaf text -> text
  Branch children -> "(" <> joinWith " " (children <#> compact) <> ")"
  Record fields -> "{" <> joinWith ", " (fields <#> \(key /\ value) -> key <> "=" <> compact value) <> "}"

indented :: Int -> Tree -> String
indented level = case _ of
  Leaf text -> text
  Branch [] -> "()"
  Record [] -> "{}"
  Branch children -> block "(" ")" (children <#> indented (level + 1))
  Record fields -> block "{" "}" (fields <#> \(key /\ value) -> key <> ": " <> indented (level + 1) value)
  where
  block open close lines = open <> "\n" <> joinWith ",\n" (lines <#> (margin (level + 1) <> _)) <> "\n" <> margin level <> close
  margin depth = power "  " depth

numbered :: Array String -> String
numbered items = joinWith "; " (Array.mapWithIndex (\index item -> show index <> ":" <> item) items)

evens :: Array Int -> String
evens numbers = "<" <> joinWith "|" (Array.filter (\number -> number `mod` 2 == 0) numbers <#> show) <> ">"

bracketed :: Array String -> String
bracketed items = joinWith "," (Array.mapWithIndex (\index item -> show index <> item) items <#> \shown -> "<" <> shown <> ">")

evenSquares :: Array Int -> String
evenSquares numbers = joinWith "+" (Array.filter (\number -> number `mod` 2 == 0) numbers <#> (\number -> number * number) <#> \square -> "(" <> show square <> ")")

tagged :: Array String -> Tree -> String
tagged tags value = "<" <> joinWith "," tags <> ">" <> compact value

twice :: Tree -> String
twice = case _ of
  Branch children -> "(" <> joinWith " " (children >>= \child -> [ twice child, "|" ]) <> ")"
  other -> compact other

main :: Array String
main =
  [ compact (Record [ "name" /\ Leaf "grün", "items" /\ Branch [ Leaf "α", Branch [] ] ])
  , indented 0 (Branch [ Leaf "α", Record [ "x" /\ Leaf "1" ] ])
  , numbered [ "zero", "eins" ]
  , evens [ 1, 2, 3, 4 ]
  , bracketed [ "a", "b" ]
  , evenSquares [ 1, 2, 3, 4 ]
  , joinWith "\n" (Array.reverse [ Leaf "z", Branch [ Leaf "a", Branch [ Leaf "b" ] ] ] <#> \value -> tagged [ "x", "y" ] value <> twice value)
  ]
