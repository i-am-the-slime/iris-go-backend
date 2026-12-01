module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldr)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let values = Array.range 1 12
  log (foldMap (\x -> show x <> ",") values)
  log (foldr (\x rest -> "<" <> show x <> ">" <> rest) "end" values)
  log (foldr (\word rest -> word <> rest) "" [ "a", "😀", "é", "" ])
  log (foldMap (\x -> if x > 6 then "+" else "-") values)
