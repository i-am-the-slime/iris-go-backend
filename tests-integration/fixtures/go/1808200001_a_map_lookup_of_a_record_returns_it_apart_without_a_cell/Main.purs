module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref as Ref

type Keyframe =
  { id :: String
  , nodes :: Set String
  , edges :: Set String
  , labels :: Map String String
  , authored :: Boolean
  }

nodesOf :: Map String Keyframe -> String -> Set String
nodesOf keyframes id = maybe Set.empty _.nodes (Map.lookup id keyframes)

authoredLabel :: Map String Keyframe -> String -> String
authoredLabel keyframes id = case Map.lookup id keyframes of
  Just keyframe | keyframe.authored -> keyframe.id
  _ -> "-"

lookupEither :: String -> Map String Keyframe -> Map String Keyframe -> Maybe Keyframe
lookupEither id first second = case Map.lookup id first of
  Nothing -> Map.lookup id second
  found -> found

labelOfEither :: Map String Keyframe -> Map String Keyframe -> String -> String
labelOfEither first second id = case lookupEither id first second of
  Just keyframe -> keyframe.id
  Nothing -> "?"

keyframe :: String -> Keyframe
keyframe id =
  { id
  , nodes: Set.fromFoldable [ id, id <> "'" ]
  , edges: Set.singleton (id <> "->")
  , labels: Map.singleton id id
  , authored: id /= "b"
  }

main :: Effect Unit
main = do
  names <- Ref.read =<< Ref.new [ "a", "b", "c" ]
  let keyframes = Map.fromFoldable (names <#> \name -> name /\ keyframe name)
  let extended = Map.insert "d" (keyframe "d") keyframes
  let counted = foldl (\total name -> total + Set.size (nodesOf keyframes name) + Set.size (nodesOf extended name)) 0 (names <> [ "d", "z" ])
  let labels = Array.intercalate "," (names <#> authoredLabel keyframes)
  let eitherLabels = Array.intercalate "," ([ "a", "d", "z" ] <#> labelOfEither keyframes extended)
  when (counted /= 14 || labels /= "a,-,c" || eitherLabels /= "a,d,?" || Map.size keyframes /= 3) do
    throw "the keyframes were not found"
