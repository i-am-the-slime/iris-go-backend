module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.HashMap as HashMap
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (logShow)
import Foreign.Object as Object

type Inner = { cells :: Array Int, names :: Object.Object Int, counts :: HashMap.HashMap Int Int, total :: Int }

type Machine = { inner :: Inner, seen :: Array Int }

bump :: Int -> Inner -> Inner
bump i inner = inner
  { cells = fromMaybe inner.cells (Array.modifyAt (i `mod` 3) (_ + i) inner.cells)
  , names = Object.insert (show (i `mod` 4)) i inner.names
  , counts = HashMap.insertWith (+) (i `mod` 5) 1 inner.counts
  , total = inner.total + i
  }

start :: Machine
start = { inner: { cells: [ 0, 0, 0 ], names: Object.singleton "seed" 0, counts: HashMap.singleton 9 9, total: 0 }, seen: [ 0 ] }

step :: Machine -> Int -> Machine
step machine i = machine { inner = bump i machine.inner, seen = Array.snoc machine.seen i }

main :: Effect Unit
main = do
  let folded = foldl step start (Array.range 1 1000)
  logShow folded.inner.cells
  logShow folded.inner.total
  logShow (Object.toUnfoldable folded.inner.names :: Array _)
  logShow (Array.sort (HashMap.toArrayBy (\k v -> [ k, v ]) folded.inner.counts))
  logShow (Array.length folded.seen)
  let again = foldl step start (Array.range 1 5)
  logShow again.inner.cells
  logShow again.seen
  logShow start.inner.cells
  logShow (Object.toUnfoldable start.inner.names :: Array _)
  logShow (HashMap.toArrayBy (\k v -> [ k, v ]) start.inner.counts)
  logShow start.seen
