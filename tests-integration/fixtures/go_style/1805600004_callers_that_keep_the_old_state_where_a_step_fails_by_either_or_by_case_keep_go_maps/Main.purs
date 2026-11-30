module Main where

import Prelude

import Control.Monad.Except (Except, runExcept, throwError)
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

data Move = Push Int Int | Pop Int | Swap Int Int

type Stacks = { heights :: Map Int Int, tops :: Map Int Int, errors :: Map String Int }

play :: Move -> Stacks -> Either String Stacks
play move stacks = case move of
  Push stack value
    | Map.lookup stack stacks.heights == Just 8 -> Left "full"
    | otherwise -> Right stacks
        { heights = Map.insertWith (+) stack 1 stacks.heights
        , tops = Map.insert stack value stacks.tops
        }
  Pop stack -> case Map.lookup stack stacks.heights of
    Nothing -> Left "empty"
    Just 1 -> Right stacks { heights = Map.delete stack stacks.heights, tops = Map.delete stack stacks.tops }
    Just height -> Right stacks { heights = Map.insert stack (height - 1) stacks.heights }
  Swap from to -> case Map.lookup from stacks.tops, Map.lookup to stacks.tops of
    Just top, Just other -> Right stacks { tops = Map.insert from other (Map.insert to top stacks.tops) }
    _, _ -> Left "nothing to swap"

checked :: Move -> Stacks -> Except String Stacks
checked move stacks = case move of
  Push stack value -> do
    when' (Map.lookup stack stacks.heights == Just 8) "full"
    pure stacks
      { heights = Map.insertWith (+) stack 1 stacks.heights
      , tops = Map.insert stack value stacks.tops
      }
  Pop stack -> case Map.lookup stack stacks.heights of
    Nothing -> throwError "empty"
    Just 1 -> pure stacks { heights = Map.delete stack stacks.heights, tops = Map.delete stack stacks.tops }
    Just height -> pure stacks { heights = Map.insert stack (height - 1) stacks.heights }
  Swap from to -> case Map.lookup from stacks.tops, Map.lookup to stacks.tops of
    Just top, Just other -> pure stacks { tops = Map.insert from other (Map.insert to top stacks.tops) }
    _, _ -> throwError "nothing to swap"
  where
  when' condition error = if condition then throwError error else pure unit

byEither :: Stacks -> Move -> Stacks
byEither stacks move = either (\error -> stacks { errors = Map.insertWith (+) error 1 stacks.errors }) identity (play move stacks)

byCase :: Stacks -> Move -> Stacks
byCase stacks move = case play move stacks of
  Right played -> played
  Left _ -> stacks

byExcept :: Stacks -> Move -> Stacks
byExcept stacks move = case runExcept (checked move stacks) of
  Left error -> stacks { errors = Map.insertWith (+) error 1 stacks.errors }
  Right played -> played

moveAt :: Int -> Move
moveAt i = case i `mod` 7 of
  0 -> Swap (i `mod` 9) ((i * 5) `mod` 9)
  k | k < 5 -> Push ((i * 4) `mod` 9) i
    | otherwise -> Pop ((i * 7) `mod` 9)

summary :: Stacks -> String
summary stacks = Array.intercalate "\n"
  [ "  heights " <> show (Map.toUnfoldable stacks.heights :: Array (Tuple Int Int))
  , "  tops " <> show (Map.toUnfoldable stacks.tops :: Array (Tuple Int Int))
  , "  errors " <> show (Map.toUnfoldable stacks.errors :: Array (Tuple String Int))
  ]

empty :: Stacks
empty = { heights: Map.empty, tops: Map.empty, errors: Map.empty }

main :: Effect Unit
main = do
  let moves = map moveAt (Array.range 1 20000)
  log "-- by either"
  log (summary (foldl byEither empty moves))
  log "-- by case"
  log (summary (foldl byCase empty moves))
  log "-- by except"
  log (summary (foldl byExcept empty moves))
