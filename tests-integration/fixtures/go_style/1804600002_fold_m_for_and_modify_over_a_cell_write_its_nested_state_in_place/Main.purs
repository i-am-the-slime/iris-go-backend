module Main where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Foldable (foldM, for_)
import Data.HashMap as HashMap
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (logShow)
import Effect.Ref as Ref
import Foreign.Object as Object

type Tally = { cells :: Array Int, names :: Object.Object Int, counts :: HashMap.HashMap Int Int }

type State = { tally :: Tally, log :: Array Int, steps :: Int }

fresh :: Unit -> State
fresh _ = { tally: { cells: [ 0, 0, 0 ], names: Object.empty, counts: HashMap.empty }, log: [], steps: 0 }

shared :: State
shared = { tally: { cells: [ 5, 5, 5 ], names: Object.singleton "kept" 1, counts: HashMap.singleton 7 7 }, log: [ 0 ], steps: 0 }

tallied :: Int -> Tally -> Tally
tallied i tally = tally
  { cells = fromMaybe tally.cells (Array.modifyAt (i `mod` 3) (_ + i) tally.cells)
  , names = Object.insert (show (i `mod` 4)) i tally.names
  , counts = HashMap.insertWith (+) (i `mod` 5) 1 tally.counts
  }

report :: State -> Effect Unit
report state = do
  logShow state.tally.cells
  logShow (Object.toUnfoldable state.tally.names :: Array _)
  logShow (Array.sort (HashMap.toArrayBy (\k v -> [ k, v ]) state.tally.counts))
  logShow (Array.length state.log)
  logShow state.steps

main :: Effect Unit
main = do
  let steps = Array.range 1 500
  folded <- foldM (\state i -> pure state { tally = tallied i state.tally, log = Array.snoc state.log i, steps = state.steps + 1 }) (fresh unit) steps
  report folded
  cell <- Ref.new shared
  for_ steps \i -> do
    state <- Ref.read cell
    Ref.write state { tally = tallied i state.tally, steps = state.steps + 1 } cell
  Ref.read cell >>= report
  modified <- Ref.new (fresh unit)
  for_ steps \i -> Ref.modify_ (\state -> state { log = Array.snoc state.log i, tally = tallied (i * 2) state.tally }) modified
  Ref.read modified >>= report
  report $ ST.run do
    ref <- STRef.new shared
    for_ steps \i -> STRef.modify (\state -> state { tally = state.tally { cells = Array.snoc state.tally.cells i } }) ref
    STRef.read ref
  report $ ST.run do
    ref <- STRef.new (fresh unit)
    ST.for 0 100 \i -> do
      state <- STRef.read ref
      void $ STRef.write state { log = Array.snoc state.log i, steps = state.steps + i } ref
    STRef.read ref
  report shared
