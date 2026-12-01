module Main where

import Prelude

import Data.Array ((..), (!!))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Console (logShow)

column :: Array (Array Int) -> Int -> Int -> Array Int
column m r j = fromMaybe [] (traverse (\i -> m !! i >>= (_ !! j)) (0 .. (r - 1)))

main :: Effect Unit
main = do
  logShow (column [ [ 1, 2 ], [ 3, 4 ] ] 2 1)
  logShow (column [ [ 1, 2 ], [ 3, 4 ] ] 3 1)
