module Main where

import Prelude

import Data.Int.Bits (shl, xor, (.&.), (.|.))
import Data.List (List(..), (:))
import Data.List as List
import Effect (Effect)
import Effect.Console (log)
import Effect.Unsafe (unsafePerformEffect)

data Tree = Leaf | Node Tree Int Tree

lengthOf :: forall a. List a -> Int
lengthOf Nil = 0
lengthOf (Cons _ rest) = 1 + lengthOf rest

sumOfSquares :: List Int -> Int
sumOfSquares Nil = 0
sumOfSquares (Cons x rest) = x * x + sumOfSquares rest

sumFrom :: Int -> List Int -> Int
sumFrom base Nil = base
sumFrom base (Cons x rest) = x + sumFrom base rest

countPositives :: List Int -> Int
countPositives Nil = 0
countPositives (Cons x rest)
  | x > 0 = 1 + countPositives rest
  | otherwise = countPositives rest

factorial :: Int -> Int
factorial n = if n <= 1 then 1 else n * factorial (n - 1)

lowBits :: Int -> Int
lowBits 0 = 0
lowBits n = (1 `shl` (n `mod` 20)) .|. lowBits (n - 1)

commonBits :: List Int -> Int
commonBits Nil = -1
commonBits (Cons x rest) = x .&. commonBits rest

mixed :: Int -> Int
mixed 0 = 0
mixed n = (n * 2654) `xor` mixed (n - 1)

leftSpine :: Tree -> Int
leftSpine Leaf = 0
leftSpine (Node left value _) = value + leftSpine left

fibonacci :: Int -> Int
fibonacci n = if n < 2 then n else fibonacci (n - 1) + fibonacci (n - 2)

traced :: Int -> Int
traced x = unsafePerformEffect do
  log ("visit " <> show x)
  pure x

sumTraced :: List Int -> Int
sumTraced Nil = traced 100
sumTraced (Cons x rest) = traced x + sumTraced rest

main :: Effect Unit
main = do
  let numbers = List.range 1 5000
  let small = 3 : -4 : 5 : 0 : -1 : 7 : Nil
  log (show (lengthOf numbers) <> " " <> show (lengthOf (Nil :: List Int)))
  log (show (sumOfSquares small) <> " " <> show (sumOfSquares Nil))
  log (show (sumFrom 1000 small) <> " " <> show (sumFrom 1000 Nil))
  log (show (countPositives small) <> " " <> show (countPositives numbers))
  let n = lengthOf numbers
  log (show (factorial (n `mod` 13)) <> " " <> show (factorial (n - n)))
  log (show (lowBits (n `mod` 31)) <> " " <> show (lowBits (n - n)))
  log (show (commonBits (15 : 7 : (n `mod` 16) : Nil)) <> " " <> show (commonBits Nil))
  log (show (mixed (n `mod` 1001)) <> " " <> show (mixed (n - n)))
  log (show (leftSpine (Node (Node (Node Leaf n Leaf) 4 Leaf) 5 (Node Leaf 100 Leaf))))
  log (show (fibonacci (n `mod` 21)))
  log (show (sumTraced (1 : 2 : 3 : Nil)))
