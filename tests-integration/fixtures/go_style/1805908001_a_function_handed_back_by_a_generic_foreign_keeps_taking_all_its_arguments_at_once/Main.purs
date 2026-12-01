module Main where

import Prelude

import Data.Array as Array
import Data.Function.Uncurried (Fn3, mkFn3, runFn3)
import Effect (Effect)
import Effect.Console (log)

foreign import handedOver :: forall a. a -> Effect a

weigh :: Int -> Int -> Int -> Int -> Int
weigh a b c d = a * 1000 + b * 100 + c * 10 + d

mix :: Fn3 Int Int Int Int
mix = mkFn3 \a b c -> a * 7 + b * 3 - c

foldCurried :: (Int -> Int -> Int -> Int -> Int) -> Int -> Int -> Int
foldCurried f i acc
  | i >= 20 = acc
  | otherwise = foldCurried f (i + 1) (f acc (i `mod` 3) (i `mod` 5) i `mod` 100003)

foldUncurried :: Fn3 Int Int Int Int -> Int -> Int -> Int
foldUncurried f i acc
  | i >= 20 = acc
  | otherwise = foldUncurried f (i + 1) (runFn3 f acc i (i `mod` 4) `mod` 100003)

main :: Effect Unit
main = do
  curried <- handedOver weigh
  uncurried <- handedOver mix
  log (show (foldCurried curried 0 1))
  log (show (foldUncurried uncurried 0 1))
  let partly = curried 1 2
  log (show (Array.zipWith partly [ 3, 4 ] [ 5, 6 ]))
  again <- handedOver partly
  log (show (Array.zipWith again [ 7 ] [ 8 ]))
