module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (logShow)

type Sieve = { next :: Int, crossed :: Array Boolean }

main :: Effect Unit
main = do
  let fresh = { next: 2, crossed: Array.replicate 40 false }
  let primes = unfoldr nextPrime fresh :: Array Int
  let started = { next: 2, crossed: Array.replicate 30 false }
  let fromStarted = unfoldr nextPrime started :: Array Int
  let fromStartedAgain = unfoldr nextPrime started :: Array Int
  logShow primes
  logShow fromStarted
  logShow fromStartedAgain
  logShow (Array.length (Array.filter identity started.crossed))
  logShow (Array.length (Array.filter identity fresh.crossed))

-- | The next prime of the sieve, and the sieve with its multiples crossed out.
nextPrime :: Sieve -> Maybe (Int /\ Sieve)
nextPrime sieve = case Array.find unmarked (Array.range sieve.next (Array.length sieve.crossed - 1)) of
  Nothing -> Nothing
  Just prime -> do
    Just (prime /\ { next: prime + 1, crossed: crossOut prime (prime * prime) sieve.crossed })
  where
  unmarked n = n >= sieve.next && not (fromMaybe true (Array.index sieve.crossed n))
  crossOut prime multiple crossed
    | multiple >= Array.length crossed = crossed
    | otherwise = crossOut prime (multiple + prime) (fromMaybe crossed (Array.updateAt multiple true crossed))
