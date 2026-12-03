module Main where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int.Bits ((.&.))
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

pairs :: Int -> Array (Int /\ Int)
pairs count = Array.range 1 count <#> \index -> do
  let masked = (index * 1103515245 + 12345) .&. 0x7FFFFFFF
  (masked `mod` 1000) /\ ((masked - 2000000000) `mod` 999)

weave :: forall r. Array (Int /\ Int) -> ST r Int
weave elements = do
  total <- STRef.new 0
  for_ elements \(a /\ b) -> void (STRef.modify (\sum -> (sum * 31 + a + b) `mod` 1000003) total)
  STRef.read total

main :: Effect Unit
main = do
  log (show (ST.run (weave (pairs 1000))))
  log (show (Array.take 3 (pairs 3)))
