module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.HashMap (HashMap)
import Data.HashMap as HashMap
import Data.Maybe (fromMaybe)
import Data.Tuple.Nested (type (/\))
import Effect (Effect)
import Effect.Console (logShow)
import Foreign.Object (Object)
import Foreign.Object as Object

type Tally =
  { counts :: Array Int
  , named :: HashMap String Int
  , labelled :: Object Int
  , seen :: Int
  }

main :: Effect Unit
main = do
  let start = { counts: Array.replicate 4 0, named: HashMap.empty, labelled: Object.empty, seen: 0 }
  let first = foldl tally start (Array.range 1 9)
  let second = foldl tally first (Array.range 10 15)
  let other = foldl tally first [ 2, 3 ]
  report first
  report second
  report other
  report start
  where
  report t = do
    logShow t.counts
    logShow (HashMap.toArrayBy (\k v -> k <> "=" <> show v) t.named # Array.sort)
    logShow (Object.toUnfoldable t.labelled :: Array (String /\ Int))
    logShow t.seen

-- | Counts a number in every way the tally keeps, with enough to it that it stays a function.
tally :: Tally -> Int -> Tally
tally t n
  | n `mod` 7 == 0 = t { seen = t.seen + 1 }
  | otherwise = do
      let slot = n `mod` 4
      let name = if n `mod` 2 == 0 then "even" else "odd"
      let label = if n < 5 then "small" else if n < 11 then "middle" else "large"
      let bumped = fromMaybe t.counts (Array.modifyAt slot (_ + n) t.counts)
      let named = HashMap.insert name (n + fromMaybe 0 (HashMap.lookup name t.named)) t.named
      let labelled = Object.insert label (n * 2 + fromMaybe 0 (Object.lookup label t.labelled)) t.labelled
      t { counts = bumped, named = named, labelled = labelled, seen = t.seen + if slot == 0 then 2 else 1 }
