module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

-- slowFibonacci 26 takes about a millisecond: worked out again in every round of the loops
-- below, it would keep the program running for minutes.
slowFibonacci :: Int -> Int
slowFibonacci n = if n < 2 then n else slowFibonacci (n - 1) + slowFibonacci (n - 2)

newtype Lazy a = Lazy (Unit -> a)

defer :: forall a. (Unit -> a) -> Lazy a
defer = Lazy

force :: forall a. Lazy a -> a
force (Lazy compute) = compute unit

chainOfThunks :: Int -> Lazy Int -> Lazy Int
chainOfThunks 0 last = last
chainOfThunks n last = chainOfThunks (n - 1) (defer \_ -> force last + 1)

rounds :: Int -> Int -> Int
rounds 0 total = total
rounds n total = rounds (n - 1) (total + slowFibonacci 26 `mod` 7)

roundsOfThunks :: Int -> Int -> Int
roundsOfThunks 0 total = total
roundsOfThunks n total = roundsOfThunks (n - 1) (total + force (chainOfThunks 1000 (defer \_ -> 0)))

-- Not a loop itself, but called in one: its closed table is built once.
squareOfDigit :: Int -> Int
squareOfDigit digit = sum (Array.index squares (digit `mod` 16))
  where
  squares = map (\n -> n * n + (slowFibonacci 26 - 121393)) (Array.range 0 15)

digitSquares :: Int -> Int -> Int
digitSquares 0 total = total
digitSquares n total = digitSquares (n - 1) (total + squareOfDigit n)

main :: Effect Unit
main = do
  count <- Ref.read =<< Ref.new 300000
  log (show (rounds count 0))
  log (show (roundsOfThunks count 0))
  log (show (digitSquares count 0))
