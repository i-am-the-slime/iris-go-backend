module Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Foldable (foldl)
import Data.List as List
import Data.Maybe (fromMaybe)
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log (show (STArray.run do
    arr <- STArray.thaw [ 1, 2, 3 ]
    ST.for 1 3 \n -> void (STArray.poke (n - 1) (foldl (\acc _ -> fromMaybe (-6) (Array.index ([] :: Array Int) acc)) (foldl (\_ _ -> (-10)) (-100) [ [ 2.5 ] ]) (List.reverse (List.fromFoldable [ Set.fromFoldable [ n, -12 ] ]))) arr)
    pure arr))
