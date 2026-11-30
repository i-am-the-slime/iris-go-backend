module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let modules = foldl (\graph index -> Map.insert (moduleName index) (imports index) graph) Map.empty (Array.range 0 40)
  let linked = modules # mapWithIndex (linkTests modules)
  log (show (Map.size modules) <> " modules, " <> show (sum (Map.values modules <#> Array.length)) <> " imports")
  log (show (Array.take 4 (resolve linked)))
  let numbered = foldl (\graph index -> Map.insert index (index `div` 3) graph) Map.empty (Array.range 0 40)
  let doubled = numbered <#> (_ * 2)
  log (show (Array.take 5 (Map.toUnfoldable (Map.filter (_ > 20) doubled) :: Array (Int /\ Int))))
  log (show (Array.fromFoldable (Map.keys (Map.filter (_ < 4) numbered))))
  log (show (sum (Array.range 0 60 <#> \index -> fromMaybe 0 (Map.lookup index doubled))))
  where
  moduleName index = "src/module-" <> show (index * 7 `mod` 41)
  imports index = if index < 2 then [] else [ moduleName (index / 2), moduleName (index - 1) ]
  linkTests modules name dependencies =
    if Map.member (name <> "/test") modules then Array.snoc dependencies (name <> "/test")
    else dependencies

-- | The modules with how many of their imports wait on others, those without imports first.
resolve :: Map String (Array String) -> Array (String /\ Int)
resolve graph = do
  let waiting = graph <#> \dependencies -> Array.length dependencies `mod` 2
  let ready = Map.keys (Map.filter (_ == 0) waiting)
  let everything = Map.keys graph
  let weighed = unfoldr (weigh waiting ready) (Map.toUnfoldable graph)
  (Set.toUnfoldable ready <#> \name -> name /\ 0) <> Array.take (Set.size everything) weighed
  where
  weigh waiting ready remaining = Array.uncons remaining <#> \{ head: name /\ dependencies, tail } -> do
    let waits dependency = if Set.member dependency ready then 0 else fromMaybe 1 (Map.lookup dependency waiting)
    (name /\ sum (dependencies <#> waits)) /\ tail
