module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

main :: Effect Unit
main = do
  let n = Array.length [ 1, 2, 3 ]
  let units = Array.zipWith (\_ _ -> unit) (Array.range 1 n) [ 1, 2 ]
  log (show (Array.snoc (Array.zipWith (\_ _ -> unit) (Array.range 1 n) [ 1, 2 ]) unit))
  log (show units)
  log (show (foldl (\count _ -> count + 1) 0 (Array.zipWith (\_ _ -> unit) (Array.range 1 n) [ 4, 5 ])))
  log (show (Array.zipWith (\a _ -> a) (Array.range 1 n) (Array.zipWith (\_ _ -> unit) [ 1, 2, 3 ] (Array.range 1 n))))
  log (show (map (const 1) (Array.zipWith (\_ _ -> unit) [ true, false ] (Array.range 1 n))))
  items <- Ref.new (Array.zipWith (\_ _ -> unit) [ true, true, false ] (Array.range 1 n))
  Ref.modify_ (\xs -> Array.snoc xs unit) items
  Ref.read items >>= \xs -> log (show xs)
