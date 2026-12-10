module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect, forE)
import Effect.Console (log)
import Effect.Ref as Ref

main :: Effect Unit
main = do
  let ys = Array.range 1 (Array.length [ 1, 2, 3 ])
  items <- Ref.new case Array.findIndex (_ == 2) ys of
    Nothing -> ys
    Just at -> Array.drop at ys
  forE 0 3 \i -> Ref.modify_ (\xs -> Array.snoc xs i) items
  Ref.read items >>= \xs -> log (show xs)
  others <- Ref.new (Array.delete 1 ys)
  Ref.modify_ (\xs -> Array.snoc xs 9) others
  Ref.read others >>= \xs -> log (show xs)
  log (show ys)
