module Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Ref as Ref
import Journal (log)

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
rounds n total = rounds (n - 1) (total + force (chainOfThunks 1000 (defer \_ -> 0)))

isKeyword :: String -> Boolean
isKeyword word = Array.elem word (Array.sort (map (_ <> "!") (Array.filter (_ /= "") [ "let", "in", "where", "do" ])))

main :: Effect Unit
main = do
  count <- Ref.read =<< Ref.new 3
  log (show (rounds count 0))
  words <- Ref.read =<< Ref.new [ "do!", "if!" ]
  log (show (map isKeyword words))
