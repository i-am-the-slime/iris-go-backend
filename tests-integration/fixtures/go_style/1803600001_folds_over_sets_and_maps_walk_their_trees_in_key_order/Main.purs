module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (all, any, elem, find, foldMap, foldl, foldr, for_, length, maximum, minimum, product, sum, traverse_)
import Data.FoldableWithIndex (foldMapWithIndex, foldlWithIndex, foldrWithIndex, forWithIndex_)
import Data.Map (Map)
import Data.Map as Map
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- a set folds in ascending order from either side"
  let primes = Set.fromFoldable [ 7, 2, 11, 5, 3, 13 ]
  log (foldl (\shown prime -> shown <> " " <> show prime) "left:" primes)
  log (foldr (\prime shown -> show prime <> " " <> shown) ":right" primes)
  log (foldMap (\prime -> "<" <> show prime <> ">") primes)
  log (show (sum primes) <> " " <> show (product primes) <> " " <> show (length primes :: Int))
  log (show (minimum primes) <> " " <> show (maximum primes))
  log "-- a set's early exits answer as the whole fold would"
  log (show (any (_ > 10) primes) <> " " <> show (any (_ > 20) primes))
  log (show (all (_ > 1) primes) <> " " <> show (all (_ < 13) primes))
  log (show (find (_ > 4) primes) <> " " <> show (find (_ > 40) primes))
  log (show (elem 5 primes) <> " " <> show (elem 6 primes))
  log "-- an empty set folds to the seed"
  let none = Set.empty :: Set Int
  log (foldl (\shown prime -> shown <> show prime) "nothing:" none <> " " <> show (sum none) <> " " <> show (any (_ > 0) none))
  log "-- a set folded before and after it is changed keeps both versions"
  let changed = Set.insert 1 (Set.delete 7 primes)
  log (show (Array.fromFoldable primes) <> " " <> show (Array.fromFoldable changed))
  log (foldl (\shown prime -> shown <> " " <> show prime) "old:" primes <> " /" <> foldl (\shown prime -> shown <> " " <> show prime) " new:" changed)
  log (show (sum primes) <> " " <> show (sum changed))
  log "-- a set of tuples folds in the order of their components"
  log (show (coveredHeight (Set.fromFoldable [ 5 /\ 9 /\ 1, 0 /\ 3 /\ 2, 2 /\ 4 /\ 3, 8 /\ 12 /\ 4, 5 /\ 6 /\ 5 ])))
  log (show (foldr (\(bottom /\ _ /\ id) ids -> [ bottom /\ id ] <> ids) [] (Set.fromFoldable [ 3 /\ 1 /\ 9, 1 /\ 2 /\ 8, 3 /\ 0 /\ 7 ])))
  log "-- a set's effects run in ascending order"
  for_ primes \prime -> log ("prime " <> show prime)
  traverse_ (\prime -> log ("again " <> show prime)) (Set.filter (_ > 6) primes)
  log "-- a map folds its values and entries in key order"
  let ages = Map.fromFoldable [ "mia" /\ 31, "ali" /\ 27, "zoe" /\ 19, "kim" /\ 44 ]
  log (foldl (\shown age -> shown <> " " <> show age) "left:" ages)
  log (foldr (\age shown -> show age <> " " <> shown) ":right" ages)
  log (foldlWithIndex (\name shown age -> shown <> " " <> name <> "=" <> show age) "entries:" ages)
  log (foldrWithIndex (\name age shown -> name <> "=" <> show age <> " " <> shown) ":entries" ages)
  log (foldMapWithIndex (\name age -> "[" <> name <> show age <> "]") ages)
  log (show (sum ages) <> " " <> show (any (_ > 40) ages) <> " " <> show (all (_ > 20) ages) <> " " <> show (find (_ < 30) ages))
  forWithIndex_ ages \name age -> log (name <> " is " <> show age)
  log "-- a map folded before and after it is changed keeps both versions"
  let older = map (_ + 1) (Map.delete "zoe" ages)
  log (show (sum ages) <> " " <> show (sum older) <> " " <> foldlWithIndex (\name shown _ -> shown <> name) "" older <> " " <> foldlWithIndex (\name shown _ -> shown <> name) "" ages)
  log (show (Map.keys older) <> " " <> show (tally ages))

-- | The total height covered by spans ordered by their bottom, as a sweep line sees them.
coveredHeight :: Set (Int /\ Int /\ Int) -> Int
coveredHeight spans = (foldl extend { height: 0, reach: 0 } spans).height
  where
  extend covered (bottom /\ top /\ _)
    | top <= covered.reach = covered
    | otherwise = { height: covered.height + top - max bottom covered.reach, reach: top }

tally :: Map String Int -> Int
tally ages = foldl (\total age -> total * 2 + age) 0 ages
