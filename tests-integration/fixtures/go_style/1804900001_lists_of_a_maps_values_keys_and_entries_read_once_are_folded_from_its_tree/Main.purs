module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (all, any, foldl, foldr, for_, length, sum, traverse_)
import Data.List (List)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Set (Set)
import Data.Set as Set
import Data.String (joinWith)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

type Book = { title :: String, pages :: Int, read :: Boolean }

main :: Effect Unit
main = do
  log "-- values and keys into arrays"
  log (show (Array.fromFoldable (Map.values shelf) <#> _.title))
  log (show (Array.fromFoldable (Map.keys shelf) :: Array Int))
  log (show (Set.toUnfoldable tags :: Array String))
  log (show (Array.fromFoldable (Set.toUnfoldable tags :: List String)))
  log (show (Array.fromFoldable (List.fromFoldable (Map.values shelf)) <#> _.pages))
  log "-- folds of the values"
  log (show (sum (Map.values shelf <#> _.pages)))
  log (show (length (Map.values shelf) :: Int))
  log (show (all _.read (Map.values shelf)) <> " " <> show (any _.read (Map.values shelf)))
  log (foldl (\titles book -> titles <> book.title <> ";") "" (Map.values shelf))
  log (foldr (\book titles -> book.title <> ";" <> titles) "" (Map.values shelf))
  log (show (foldl (\count tag -> count + Array.length (Array.fromFoldable [ tag ])) 0 (Set.toUnfoldable tags :: List String)))
  log "-- filters, maps, reversals and sorts on the way"
  log (show (length (List.filter _.read (Map.values shelf)) :: Int))
  log (show (Array.fromFoldable (List.filter (\book -> book.pages > 200) (Map.values shelf)) <#> _.title))
  log (show (Array.fromFoldable (List.reverse (Map.values shelf <#> _.pages))))
  log (show (sum (List.reverse (List.filter (_ > 150) (Map.values shelf <#> _.pages)))))
  log (show (Array.fromFoldable (List.sortBy (comparing _.pages) (Map.values shelf)) <#> _.title))
  log (joinWith ", " (Array.fromFoldable (Map.values shelf) # Array.filter (not <<< _.read) <#> \book -> show book.pages))
  log (joinWith ", " (show <$> Array.fromFoldable (Map.keys (Map.filter _.read shelf))))
  log "-- entries"
  log (show ((Map.toUnfoldable shelf :: Array (Int /\ Book)) <#> \(key /\ book) -> show key <> book.title))
  log (show (Array.fromFoldable (Map.toUnfoldable shelf :: List (Int /\ Book)) <#> \(key /\ book) -> key + book.pages))
  log "-- effects over the values"
  for_ (Map.values shelf) \book -> log ("for " <> book.title)
  traverse_ (\tag -> log ("tag " <> tag)) (Set.toUnfoldable tags :: List String)
  log "-- empty"
  log (show (Array.fromFoldable (Map.values (Map.empty :: Map Int Book)) <#> _.title))
  log (show (sum (Map.values (Map.empty :: Map Int Int))))

shelf :: Map Int Book
shelf = Map.fromFoldable
  [ 7 /\ { title: "Dune", pages: 412, read: true }
  , 2 /\ { title: "Emma", pages: 160, read: false }
  , 9 /\ { title: "Ubik", pages: 202, read: true }
  , 4 /\ { title: "Kim", pages: 190, read: false }
  , 1 /\ { title: "Beloved", pages: 324, read: true }
  ]

tags :: Set String
tags = Set.fromFoldable [ "sf", "classic", "novel", "sf", "award" ]
