module Main where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array (range)
import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log (show (ST.run tally))
  for_ (range 0 5) \n -> log (describe n)
  where
  tally :: forall r. ST r (Array Int)
  tally = do
    pushes <- STRef.new 0
    pops <- STRef.new 0
    other <- STRef.new 0
    ST.for 0 40 \n -> case n `mod` 8 of
      0 -> void (STRef.modify (_ + n) pushes)
      1 -> void (STRef.modify (_ + n) pushes)
      2 -> void (STRef.modify (_ + n) pushes)
      3 -> void (STRef.modify (_ + 1) other)
      4 -> void (STRef.modify (_ + n) pops)
      5 -> void (STRef.modify (_ + n) pops)
      6 -> void (STRef.modify (_ + 1) pops)
      _ -> void (STRef.modify (_ + 1) other)
    a <- STRef.read pushes
    b <- STRef.read pops
    c <- STRef.read other
    pure [ a, b, c ]
  describe n = case n of
    0 -> "zero " <> show (n * 2)
    1 -> "small " <> show (n * 2)
    2 -> "small " <> show (n * 2)
    3 -> "zero " <> show (n * 2)
    _ -> "big"
