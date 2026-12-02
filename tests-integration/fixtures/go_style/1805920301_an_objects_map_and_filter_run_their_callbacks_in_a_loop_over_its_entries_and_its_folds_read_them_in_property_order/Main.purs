module Main where

import Prelude

import Data.Array as Array
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object (Object)
import Foreign.Object as Object

pairs :: Int -> Array (Tuple String Int)
pairs count = map (\i -> Tuple (key i) (i + 1)) (Array.range 0 (count - 1))
  where
  key i = if i `mod` 4 == 0 then show (count - i) else "k" <> show i

entries :: forall a. Object a -> Array (Tuple String a)
entries = Object.toUnfoldable

keysInFoldOrder :: forall a. Object a -> String
keysInFoldOrder = Object.fold (\text key _ -> text <> key <> ",") ""

isEven :: Int -> Boolean
isEven value = value `mod` 2 == 0

tripled :: Int -> Int
tripled value = value * 3

labelled :: String -> Int -> String
labelled key value = key <> "=" <> show value

main :: Effect Unit
main = do
  let small = Object.fromFoldable (pairs 6)
  let large = Object.fromFoldable (pairs 30)
  log (keysInFoldOrder small)
  log (keysInFoldOrder large)
  log (show (Object.fold (\total _ value -> (total * 3 + value) `mod` 1000003) 0 large))
  log (show (entries (map tripled small)))
  log (show (entries (Object.mapWithKey (\key _ -> key <> "!") large)))
  log (show (entries (Object.mapWithKey labelled small)))
  let offset = Object.size small
  log (show (entries (Object.filter isEven (map (add offset) large))))
  log (show (entries (Object.filterWithKey (\key value -> key < "k2" && value > 3) (Object.mapWithKey (\key value -> value * String.length key) large))))
  log (show (entries (Object.filter (const true) (map tripled small))))
  let none = Object.filter (_ > 1000) large
  log (show (Object.size none) <> " " <> show (Object.lookup "k1" none))
  let kept = Object.filter (\value -> value `mod` 3 /= 0) large
  log (show (Object.size kept) <> " " <> show (Object.lookup "k5" kept) <> " " <> show (Object.lookup "k2" kept) <> " " <> show (Object.lookup "26" kept))
  log (keysInFoldOrder kept)
  log (show (map (_ + 1) (Object.lookup "k9" (map tripled large))))
