module Main where

import Prelude

import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console (log)

data List a = Nil | Cons a (List a)

range :: Int -> Int -> List Int
range start end = go end Nil
  where
  go curr acc = if curr < start then acc else go (curr - 1) (Cons curr acc)

countdown :: Int -> Int -> List Int
countdown start end = go start Nil
  where
  go curr acc = if curr > end then acc else go (curr + 1) (Cons curr acc)

filterReversed :: (Int -> Boolean) -> List Int -> List Int
filterReversed keep list = go list Nil
  where
  go Nil acc = acc
  go (Cons x xs) acc = if keep x then go xs (Cons x acc) else go xs acc

filter :: forall a. (a -> Boolean) -> List a -> List a
filter keep list = go list Nil
  where
  go Nil acc = reverse acc
  go (Cons x xs) acc = if keep x then go xs (Cons x acc) else go xs acc

mapReversed :: (Int -> Int) -> List Int -> List Int
mapReversed f list = go list Nil
  where
  go Nil acc = acc
  go (Cons x xs) acc = go xs (Cons (f x) acc)

reverse :: forall a. List a -> List a
reverse list = go list Nil
  where
  go Nil acc = acc
  go (Cons x xs) acc = go xs (Cons x acc)

foldl :: forall a b. (b -> a -> b) -> b -> List a -> b
foldl _ acc Nil = acc
foldl f acc (Cons x xs) = foldl f (f acc x) xs

digits :: Int -> List Int -> Int
digits base list = go list 0
  where
  go Nil acc = acc
  go (Cons x xs) acc = go xs ((acc * base + x) `mod` 1000003)

sieve :: List Int -> List Int
sieve Nil = Nil
sieve (Cons p xs) = Cons p (sieve (filter (\x -> not (x `mod` p == 0)) xs))

climb :: List Int -> List Int
climb Nil = Nil
climb (Cons p xs) = Cons p (climb (filter (\x -> x > p + 1) xs))

sumList :: List Int -> Int
sumList = foldl (+) 0

main :: Effect Unit
main = do
  for_ [ -2, 0, 1, 9, 30 ] \n -> do
    log (show (foldl (+) 0 (filterReversed (\x -> x `mod` 2 == 0) (range 1 n))))
    log (show (digits 10 (filterReversed (\x -> x `mod` 3 /= 0) (range 1 n))))
    log (show (digits 7 (filter (\x -> x `mod` 3 /= 0) (countdown n 12))))
    log (show (digits 3 (mapReversed (\x -> x * x - n) (range (n - 4) n))))
    log (show (sumList (sieve (range 2 (n * 20)))))
    log (show (digits 5 (sieve (range 2 n))))
    log (show (digits 5 (sieve (range (n - 3) (n + 25)))))
    log (show (digits 2 (sieve (countdown (-3) n))))
    log (show (digits 3 (climb (range n (n + 12)))))
