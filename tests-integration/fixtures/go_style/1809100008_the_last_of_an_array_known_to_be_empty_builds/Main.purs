module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let
    lastOne = Array.last (either (\_ -> fromMaybe ([] :: Array Number) (Array.deleteAt 1000 ([] :: Array Number))) (\_ -> Array.filter (\_ -> true) [ 100.0, 2.5 ]) (Left 1 :: Either Int Int))
  when (Array.elem (Just "x") [ Just "\xFEFF", Just "x" ]) (log (show lastOne))
  let
    firstOne = Array.head (either (\_ -> fromMaybe ([] :: Array Int) (Array.deleteAt 3 ([] :: Array Int))) (\_ -> [ 7 ]) (Left 1 :: Either Int Int))
  when (Array.elem 2 [ 1, 2 ]) (log (show firstOne))
