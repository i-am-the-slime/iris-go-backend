module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, minimumBy)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Ord (comparing)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

queues :: Map Int (Map String Int)
queues = foldl add Map.empty (Array.range 1 40)
  where
  add tenants number = Map.insertWith Map.union ((number * 7) `mod` 9) (Map.singleton ("job" <> show number) number) tenants

busiest :: Map Int (Map String Int) -> Maybe (Int /\ Int)
busiest tenants = minimumBy (comparing (\(_ /\ size) -> negate size)) (Array.mapMaybe sized (Map.toUnfoldable tenants))
  where
  sized (tenant /\ waiting) = if Map.isEmpty waiting then Nothing else Just (tenant /\ Map.size waiting)

main :: Effect Unit
main = do
  log (show (Map.toUnfoldable (Map.empty :: Map Int String) :: Array (Int /\ String)))
  log (show (Map.toUnfoldable (Map.singleton 1 "one") :: Array (Int /\ String)))
  let words = Map.fromFoldable (Array.range 1 30 <#> \n -> show ((n * 11) `mod` 17) /\ n)
  let entries = Map.toUnfoldable words :: Array (String /\ Int)
  log (show entries)
  log (show (Array.length entries) <> " " <> show (Map.size words))
  let again = Map.toUnfoldable (Map.insert "zz" 0 words) :: Array (String /\ Int)
  log (show (Array.drop 15 again) <> " " <> show (Array.length entries))
  log (show (busiest queues))
  log (show ((Map.toUnfoldable queues :: Array (Int /\ Map String Int)) <#> \(tenant /\ waiting) -> tenant /\ (Map.toUnfoldable waiting :: Array (String /\ Int))))
