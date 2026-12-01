module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Console (log)

bumpedUnless :: Int -> Array Int -> Maybe (Array Int)
bumpedUnless rejected = traverse \value -> if value == rejected then Nothing else Just (value + 1)

describe :: Maybe (Array Int) -> String
describe = case _ of
  Nothing -> "nothing"
  Just values -> show values <> " of " <> show (Array.length values) <> ", snoc " <> show (Array.snoc values 0)

main :: Effect Unit
main = do
  let values = Array.range 1 6
  log (describe (bumpedUnless 1 values))
  log (describe (bumpedUnless 4 values))
  log (describe (bumpedUnless 6 values))
  log (describe (bumpedUnless 9 values))
  log (describe (bumpedUnless 1 []))
  log (describe (bumpedUnless 1 (Array.filter (_ > 10) values)))
  log (show (Array.range 0 8 <#> \rejected -> map Array.length (bumpedUnless rejected values)))
