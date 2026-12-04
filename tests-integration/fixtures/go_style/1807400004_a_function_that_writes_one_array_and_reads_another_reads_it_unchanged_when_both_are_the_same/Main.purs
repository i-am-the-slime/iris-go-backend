module Main where

import Prelude

import Data.Array as Array
import Data.Tuple.Nested ((/\))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

overwriteFirstReadSecond :: Int -> Int -> Array Int -> Array Int -> { changed :: Array Int, seen :: String }
overwriteFirstReadSecond rounds value written read
  | rounds > 0 = overwriteFirstReadSecond (rounds - 1) value written read
  | otherwise = { changed: orEmpty (Array.updateAt 0 value written), seen: show read }

appendFirstReadSecond :: Int -> Int -> Array Int -> Array Int -> { changed :: Array Int, seen :: Int }
appendFirstReadSecond rounds value written read
  | rounds > 0 = appendFirstReadSecond (rounds - 1) value written read
  | otherwise = { changed: Array.snoc written value, seen: Array.length read }

main :: Effect Unit
main = do
  let numbers = Array.range 1 5
  let overwritten = overwriteFirstReadSecond 3 99 numbers numbers
  log overwritten.seen
  log (show overwritten.changed)
  let more = Array.range 1 5 <#> (_ * 2)
  let appended = appendFirstReadSecond 3 7 more more
  log (show appended.seen)
  log (show appended.changed)

orEmpty :: Maybe (Array Int) -> Array Int
orEmpty = case _ of
  Just numbers -> numbers
  Nothing -> []
