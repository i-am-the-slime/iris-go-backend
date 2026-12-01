module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

newtype Lazy a = Lazy (Unit -> a)

defer :: forall a. (Unit -> a) -> Lazy a
defer = Lazy

force :: forall a. Lazy a -> a
force (Lazy thunk) = thunk unit

buildThunks :: Int -> Lazy Int -> Lazy Int
buildThunks 0 acc = acc
buildThunks n acc = buildThunks (n - 1) (defer \_ -> force acc + 1)

data Shape = Circle Int | Rectangle { width :: Int, height :: Int } | Group (Array Shape)

area :: Shape -> Int
area = case _ of
  Circle radius -> 3 * radius * radius
  Rectangle { width, height } -> width * height
  Group shapes -> go 0 0
    where
    go index total
      | index >= Array.length shapes = total
      | otherwise = case Array.index shapes index of
          Nothing -> total
          Just shape -> go (index + 1) (total + area shape)

isPrime :: Int -> Boolean
isPrime n = n > 1 && go 2
  where
  go divisor
    | divisor * divisor > n = true
    | n `mod` divisor == 0 = false
    | otherwise = go (divisor + 1)

countTo :: Int -> Int -> Int
countTo limit = go 0
  where
  go acc index
    | index > limit = acc
    | otherwise = go (acc + index `mod` 7) (index + 1)

collatzSteps :: Int -> Int
collatzSteps = go 0
  where
  go steps n
    | n == 1 = steps
    | n `mod` 2 == 0 = go (steps + 1) (n / 2)
    | otherwise = go (steps + 1) (3 * n + 1)

runForced :: Int -> Int -> Int
runForced 0 acc = acc
runForced n acc = runForced (n - 1) (acc + force (buildThunks 300 (defer \_ -> 0)))

main :: Effect Unit
main = do
  log (show (force (buildThunks 1000 (defer \_ -> 0))))
  log (show (runForced (Array.length (Array.range 1 25)) 0))
  log (show (area (Group [ Circle 2, Rectangle { width: 3, height: 4 }, Group [ Circle 1 ] ])))
  log (show (isPrime 7919 && not (isPrime 7917)))
  log (show (countTo 3000000 1))
  log (show (collatzSteps 27))
  log (show (sum (Array.range 1 40 <#> \n -> collatzSteps n)))
