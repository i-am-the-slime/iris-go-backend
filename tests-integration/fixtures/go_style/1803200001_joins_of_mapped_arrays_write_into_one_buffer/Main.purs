module Main where

import Prelude

import Data.Array as Array
import Data.Monoid (power)
import Data.String (joinWith)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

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

glued :: Array String -> String
glued pieces = joinWith "" (pieces <#> \piece -> piece <> piece)

tree :: Tree
tree = Record
  [ "name" /\ Leaf "grün"
  , "items" /\ Branch [ Leaf "α", Branch [], Branch [ Leaf "😀", Leaf "" ], Record [] ]
  , "deep" /\ Record [ "x" /\ Branch [ Leaf "1" ] ]
  ]

main :: Effect Unit
main = do
  log "-- compact, nested"
  log (compact tree)
  log "-- indented, nested"
  log (indented 0 tree)
  log "-- empty containers"
  log (compact (Branch []))
  log (compact (Record []))
  log (indented 0 (Branch []))
  log "-- one element has no separator"
  log (compact (Branch [ Leaf "only" ]))
  log (indented 1 (Branch [ Leaf "only" ]))
  log "-- empty elements keep their separators"
  log (compact (Branch [ Leaf "", Leaf "", Leaf "" ]))
  log "-- with positions"
  log (numbered [ "zero", "eins", "二" ])
  log (numbered [])
  log "-- a filter before the map keeps the separators between kept ones"
  log (evens [ 1, 2, 3, 4, 5, 6 ])
  log (evens [ 1, 3 ])
  log "-- an empty separator"
  log (glued [ "a", "ß", "😀" ])
  log "-- surrogate halves joined by an empty separator"
  log (show (CodeUnits.length (glued [ CodeUnits.take 1 "😀", CodeUnits.drop 1 "😀" ])))
  log (joinWith "" [ CodeUnits.take 1 "😀", CodeUnits.drop 1 "😀" ])
  log (joinWith "" ([ "😀", "😁" ] <#> CodeUnits.take 1 >>> (_ <> CodeUnits.drop 1 "😀")))
