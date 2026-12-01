module Main where

import Prelude

import Data.Lazy (Lazy, defer, force)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)

buildChain :: Int -> Lazy Int -> Lazy Int
buildChain 0 l = l
buildChain k l =
  let
    mapped = map (\x -> (x + k) `mod` 1000003) l
    bound = mapped >>= \x -> defer \_ -> (x * 2 + 1) `mod` 1000003
    applied = (\a b -> (a + b) `mod` 1000003) <$> bound <*> defer \_ -> k
  in
    buildChain (k - 1) applied

counted :: Ref.Ref Int -> Int -> Lazy Int
counted ref n = defer \_ -> unsafePerformEffect do
  Ref.modify_ (_ + 1) ref
  pure (n * 10)

main :: Effect Unit
main = do
  log (show (force (buildChain 100 (defer \_ -> 7))))
  ref <- Ref.new 0
  let shared = counted ref 4
  let twice = defer \_ -> force shared + force shared
  let once = defer \_ -> force (counted ref 5) + 1
  log (show (force twice) <> " " <> show (force twice))
  log (show (force once) <> " " <> show (force once))
  Ref.read ref >>= show >>> log
  let unused = defer \_ -> force (counted ref 6)
  let kept = map (_ + 1) unused
  Ref.read ref >>= show >>> log
  log (show (force kept))
  Ref.read ref >>= show >>> log
