module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_, length, sum)
import Data.List (List)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

type Summary = { efforts :: List Int, total :: Int }

type Model = { efforts :: Map Int Int, summaries :: Array Summary, seen :: Int }

main :: Effect Unit
main = do
  let final = foldl step { efforts: Map.empty, summaries: [], seen: 0 } (Array.range 1 30)
  log (show (Array.length final.summaries) <> " summaries, " <> show final.seen <> " seen")
  for_ final.summaries \summary -> log (show (Array.fromFoldable summary.efforts) <> " = " <> show summary.total)
  log (show (twice (Map.values final.efforts)))
  log (show (Array.fromFoldable (rest (Map.values final.efforts))))

step :: Model -> Int -> Model
step model n = do
  let efforts = Map.insert (n `mod` 9) (n * n `mod` 17) model.efforts
  let listed = Map.values efforts
  let seen = model.seen + length listed + sum listed
  if n `mod` 10 == 0 then model { efforts = efforts, summaries = Array.snoc model.summaries (summarise listed), seen = seen }
  else model { efforts = efforts, seen = seen }

summarise :: List Int -> Summary
summarise efforts = { efforts, total: sum efforts }

twice :: List Int -> Int
twice efforts = sum efforts * length efforts

rest :: List Int -> List Int
rest efforts = fromMaybe efforts (List.tail efforts)
