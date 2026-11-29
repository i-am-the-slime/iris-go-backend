module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (logShow)

type Chain = Map String (Map String Int)

main :: Effect Unit
main = do
  let words = [ "a", "b", "a", "c", "a", "b", "b", "a" ]
  let pairs = Array.zip words (Array.drop 1 words)
  let half = foldl follow Map.empty (Array.take 3 pairs)
  let whole = foldl follow half (Array.drop 3 pairs)
  let other = foldl follow half [ "c" /\ "c" ]
  logShow (flatten half)
  logShow (flatten whole)
  logShow (flatten other)
  logShow (flatten (foldl counted Map.empty pairs))

-- | Counts that `next` followed `word`.
follow :: Chain -> (String /\ String) -> Chain
follow chain (word /\ next) = Map.alter (Just <<< maybe (Map.singleton next 1) (Map.insertWith (+) next 1)) word chain

-- | The same, reading the counts of the word before writing them.
counted :: Chain -> (String /\ String) -> Chain
counted chain (word /\ next) = case Map.lookup word chain of
  Nothing -> Map.insert word (Map.singleton next 1) chain
  Just counts -> Map.insert word (Map.insertWith (+) next (Map.size counts) counts) chain

flatten :: Chain -> Array (String /\ Array (String /\ Int))
flatten chain = Map.toUnfoldable chain <#> \(word /\ counts) -> word /\ Map.toUnfoldable counts
