module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

wordsBy :: Char -> String -> Array String
wordsBy separator text = go 0 { words: [], current: "" }
  where
  go index state = case CodeUnits.charAt index text of
    Nothing -> Array.snoc state.words state.current
    Just c
      | c == separator -> go (index + 1) { words: Array.snoc state.words state.current, current: "" }
      | otherwise -> go (index + 1) state { current = state.current <> CodeUnits.singleton c }

numberedWords :: String -> Array String
numberedWords text = go 0 { words: [], current: "" }
  where
  go index state = case CodeUnits.charAt index text of
    Nothing -> Array.snoc state.words state.current
    Just ' ' -> go (index + 1) { words: Array.snoc state.words state.current, current: "" }
    Just c -> go (index + 1) state { current = state.current <> show index <> CodeUnits.singleton c }

tupled :: String -> Array String
tupled text = do
  let words /\ current = foldl step ([] /\ "") (CodeUnits.toCharArray text)
  Array.snoc words current
  where
  step (words /\ current) c
    | c == ' ' = Array.snoc words current /\ ""
    | otherwise = words /\ (current <> CodeUnits.singleton c)

main :: Effect Unit
main = do
  log (joinWith "|" (wordsBy ',' "ab,cd,,efg,😀x"))
  log (joinWith "|" (numberedWords "ab cd e"))
  log (joinWith "|" (tupled "one two three"))
