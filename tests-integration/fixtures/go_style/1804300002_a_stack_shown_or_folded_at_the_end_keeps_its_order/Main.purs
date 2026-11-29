module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log, logShow)

pushAll :: Array Int -> Array Int -> Array Int
pushAll stack values = case Array.uncons values of
  Nothing -> stack
  Just { head, tail } -> pushAll (Array.cons head stack) tail

popWhileOdd :: Array Int -> Array Int
popWhileOdd stack = case Array.uncons stack of
  Just { head, tail } | head `mod` 2 == 1 -> popWhileOdd tail
  _ -> stack

main :: Effect Unit
main = do
  let stack = pushAll [ 100, 200 ] [ 1, 2, 3, 4, 5 ]
  logShow stack
  logShow (popWhileOdd stack)
  log (show (foldl (\shown n -> shown <> " " <> show n) "folded:" stack))
  logShow (sum stack)
  logShow (map (_ * 10) stack)
  logShow (stack <> [ 0 ])
  logShow (Array.reverse stack)
  logShow (stack == [ 5, 4, 3, 2, 1, 100, 200 ])
