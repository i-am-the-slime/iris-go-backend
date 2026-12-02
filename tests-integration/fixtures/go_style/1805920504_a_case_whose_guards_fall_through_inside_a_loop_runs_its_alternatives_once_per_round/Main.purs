module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, minimumBy)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord (comparing)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

type Job = { id :: Int, priority :: Int }

eligibleHead :: Map Int Int -> Int /\ Map Int Job -> Maybe Job
eligibleHead running (tenant /\ queue)
  | fromMaybe 0 (Map.lookup tenant running) < 2 = _.value <$> Map.findMin queue
  | otherwise = Nothing

best :: Map Int Int -> Array (Int /\ Map Int Job) -> Maybe Job
best running queues = minimumBy (comparing (\job -> negate job.priority)) (Array.mapMaybe (eligibleHead running) queues)

classify :: Maybe Int -> Array Int
classify = case _ of
  Just n | n `mod` 15 == 0 -> [ n, n ]
  Just n | n `mod` 3 == 0 -> [ n ]
  Just n | n > 40 -> [ -n ]
  _ -> []

main :: Effect Unit
main = do
  let numbers = Array.range 1 50 <#> \n -> if n `mod` 4 == 0 then Nothing else Just n
  log (show (numbers >>= classify))
  log (show (foldl (\total n -> total + Array.length (classify n)) 0 numbers))
  let queues = Array.range 0 5 <#> \tenant -> tenant /\ Map.fromFoldable (Array.range 1 tenant <#> \id -> id /\ { id: 10 * tenant + id, priority: (tenant * id) `mod` 7 })
  let rounds = Array.range 0 6 <#> \round -> best (Map.fromFoldable (Array.range 0 5 <#> \tenant -> tenant /\ ((tenant + round) `mod` 4))) queues
  log (show (rounds <#> map _.id))
