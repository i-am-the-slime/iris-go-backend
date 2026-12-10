module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldr, for_)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = for_ [ 0, 3 ] \n -> do
  let evens = Array.filter (\x -> x `mod` 2 == 0) (Array.range (-n) n)
  log (show (foldr (\x acc -> x - acc) 0 (Array.mapWithIndex (\i x -> i - x) (Array.range 1 n <> evens))) <> " " <> show (map (_ * 2) (Array.mapWithIndex (\i x -> i - x) (Array.range 1 n <> Array.filter (\x -> x `mod` 2 == 0) (Array.range (-n) n)))))
  log (show (map (_ * 2) (Array.mapWithIndex (\i x -> i * 10 + x) (Array.concat [ evens, Array.range 1 n, evens ]))))
  log (show (Array.mapWithIndex (\i x -> i - x) (Array.mapWithIndex (\i x -> i * 10 + x) (evens <> Array.range 1 n))))
  log (show (map show (Array.mapWithIndex (\i x -> i + x) (Array.filter (_ > 0) (Array.range (-n) n) <> evens))))
