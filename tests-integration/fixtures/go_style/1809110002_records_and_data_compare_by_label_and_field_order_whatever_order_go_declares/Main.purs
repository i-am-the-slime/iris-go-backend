module Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Console (log)

-- | Go declares b and d before a and c, as Ints are wider than Chars, yet records still compare,
-- | show and sort by their labels in order.
type Mixed = { a :: Char, b :: Int, c :: Char, d :: Int }

data Pair = Pair Char Int Boolean Number

derive instance Eq Pair
derive instance Ord Pair

instance Show Pair where
  show (Pair char int boolean number) = "(Pair " <> show char <> " " <> show int <> " " <> show boolean <> " " <> show number <> ")"

mixed :: Char -> Int -> Mixed
mixed letter n = { a: letter, b: n, c: 'y', d: n * 2 }

main :: Effect Unit
main = do
  let first = mixed 'b' 1
  let second = mixed 'a' 2
  log (show (compare first second))
  log (show (first == second))
  log (show first)
  log (show (Array.sortBy (comparing identity) [ first, second, mixed 'a' 1 ]))
  log (show (compare (Pair 'b' 1 false 0.5) (Pair 'a' 2 true 1.5)))
  log (show (Array.sort [ Pair 'b' 1 false 0.5, Pair 'a' 2 true 1.5, Pair 'a' 2 false 9.0 ]))
