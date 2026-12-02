module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

data Value
  = Text String
  | Object (Map String Value)

-- | Objects kept in an array stay trees, so each lookup walks their nodes.
objects :: Array Value
objects = map object [ 0, 1, 2, 3 ]
  where
  object index = Object
    ( Map.fromFoldable
        [ "name" /\ Text ("item " <> show index)
        , "names" /\ Text "plural"
        , "name of the item, long enough to share a prefix A" /\ Text "first long"
        , "name of the item, long enough to share a prefix B" /\ Text "second long"
        , "" /\ Text "empty key"
        , "\xFF61" /\ Text "halfwidth stop"
        , "😀" /\ Text "astral"
        , "nested" /\ Object (Map.fromFoldable [ "inner" /\ Text ("inner " <> show index) ])
        ]
    )

field :: String -> Value -> Maybe Value
field key = case _ of
  Object fields -> Map.lookup key fields
  Text _ -> Nothing

display :: Maybe Value -> String
display = case _ of
  Just (Text text) -> text
  Just (Object fields) -> "object of " <> show (Map.size fields)
  Nothing -> "missing"

keys :: Array String
keys =
  [ "name", "names", "nam", "name of the item, long enough to share a prefix A"
  , "name of the item, long enough to share a prefix B", "name of the item, long enough to share a prefix C"
  , "", "\xFF61", "😀", "nested", "zzz"
  ]

main :: Effect Unit
main = do
  for_ (Array.take 2 objects) \value ->
    for_ keys \key -> log (show key <> " -> " <> display (field key value))
  for_ objects \value -> log (display (field "nested" value >>= field "inner"))
  let grown = foldl (\fields key -> Map.insert key (Text ("new " <> key)) fields) Map.empty keys
  let shrunk = foldl (flip Map.delete) grown [ "names", "nam", "missing" ]
  log (show (Array.fromFoldable (Map.keys shrunk)))
  log (display (Map.lookup "\xFF61" shrunk) <> ", " <> display (Map.lookup "😀" shrunk))
