module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

known :: Array String
known = [ "users", "posts", "comments" ]

extra :: Array String
extra = [ "widgets", "gadgets" ]

nameAt :: Int -> String
nameAt index = fromMaybe "?" (Array.index (known <> extra) index)

withNumber :: Int -> Array String
withNumber number = Array.snoc (known <> extra) (show number)

reversedFirst :: Int -> String
reversedFirst index = fromMaybe "?" (Array.index (Array.reverse (known <> extra)) index)

unusedUnlessAsked :: Boolean -> Int -> String
unusedUnlessAsked asked index = if asked then fromMaybe "none" (Array.index (Array.concat [ extra, known ]) index) else "skipped"

main :: Effect Unit
main = do
  for_ (Array.range (-1) 5) \index -> log (show index <> " " <> nameAt index <> " " <> reversedFirst index)
  let first = withNumber 1
  let second = withNumber 2
  log (show first)
  log (show second)
  log (show (Array.length (known <> extra)))
  log (unusedUnlessAsked false 0 <> " " <> unusedUnlessAsked true 0 <> " " <> unusedUnlessAsked true 9)
  log (show (foldl (\total index -> total + Array.length (withNumber index)) 0 (Array.range 1 1000)))
