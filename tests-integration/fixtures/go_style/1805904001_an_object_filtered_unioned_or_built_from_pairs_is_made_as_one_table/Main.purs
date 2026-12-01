module Main where

import Prelude

import Data.Array as Array
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object (Object)
import Foreign.Object as Object

pairs :: Int -> Array (Tuple String Int)
pairs count = map (\i -> Tuple (key i) (i + 1)) (Array.range 0 (count - 1))
  where
  key i = if i `mod` 3 == 0 then show (i * 7 `mod` 50) else "k" <> show i

entries :: Object Int -> Array (Tuple String Int)
entries = Object.toUnfoldable

main :: Effect Unit
main = do
  let small = Object.fromFoldable (pairs 6)
  let large = Object.fromFoldable (pairs 40 <> pairs 12)
  log (show (entries small))
  log (show (Object.size large) <> " " <> show (Object.lookup "k10" large) <> " " <> show (Object.lookup "21" large))
  let evens = Object.filter (\v -> v `mod` 2 == 0) (map (\v -> v * 3 + 1) large)
  log (show (entries evens))
  log (show (Object.lookup "k13" evens) <> " " <> show (Object.lookup "k14" evens))
  let keyed = Object.filterWithKey (\k v -> k > "k2" || v < 4) large
  log (show (entries keyed))
  let merged = Object.union small (Object.fromFoldable [ Tuple "k1" 100, Tuple "zz" 7, Tuple "0" 9 ])
  log (show (entries merged))
  let wide = Object.union large (Object.fromFoldable (pairs 30 <#> \(Tuple k v) -> Tuple (k <> "x") v))
  log (show (Object.size wide) <> " " <> show (Object.lookup "k5x" wide) <> " " <> show (Object.lookup "k5" wide))
  log (show (Object.size (Object.union Object.empty large)) <> " " <> show (Object.size (Object.union small Object.empty)))
  log (show (entries large == entries (Object.filter (const true) large)))
