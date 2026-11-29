module Main where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Foldable (foldM, for_)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log, logShow)
import Effect.Ref as Ref

type Machine = { inner :: { cells :: Array Int, total :: Int }, seen :: Array Int }

start :: Unit -> Machine
start _ = { inner: { cells: [ 0, 0, 0 ], total: 0 }, seen: [] }

readTwice :: Array Int -> Effect Unit
readTwice steps = do
  twice <- Ref.new (start unit)
  kept <- Ref.new (start unit)
  for_ steps \i -> do
    s <- Ref.read twice
    t <- Ref.read twice
    Ref.write (s { inner = s.inner { cells = fromMaybe s.inner.cells (Array.modifyAt (i `mod` 3) (_ + i) s.inner.cells) } }) twice
    when (i == 3) (Ref.write t kept)
  Ref.read twice >>= \m -> logShow m.inner.cells
  Ref.read kept >>= \m -> logShow m.inner.cells

writtenSometimes :: Array Int -> Effect Unit
writtenSometimes steps = do
  sometimes <- Ref.new (start unit)
  for_ steps \i -> do
    s <- Ref.read sometimes
    let next = s { inner = s.inner { cells = fromMaybe s.inner.cells (Array.modifyAt (i `mod` 3) (_ + i) s.inner.cells) } }
    when (i /= 4) (Ref.write next sometimes)
  Ref.read sometimes >>= \m -> logShow m.inner.cells

writtenFromOutside :: Array Int -> Effect Unit
writtenFromOutside steps = do
  outside <- Ref.new (start unit)
  let fixed = { inner: { cells: [ 7, 7, 7 ], total: 0 }, seen: [] }
  for_ steps \i -> do
    Ref.write fixed outside
    s <- Ref.read outside
    Ref.write (s { inner = s.inner { cells = fromMaybe s.inner.cells (Array.modifyAt (i `mod` 3) (_ + i) s.inner.cells) } }) outside
  Ref.read outside >>= \m -> logShow m.inner.cells
  logShow fixed.inner.cells

readByAClosure :: Array Int -> Effect Unit
readByAClosure steps = do
  later <- Ref.new (start unit)
  saved <- Ref.new (pure unit)
  for_ steps \i -> do
    s <- Ref.read later
    when (i == 2) (Ref.write (logShow s.inner.cells) saved)
    Ref.write (s { inner = s.inner { cells = fromMaybe s.inner.cells (Array.modifyAt (i `mod` 3) (_ + i) s.inner.cells) } }) later
  join (Ref.read saved)

answeredByModify :: Array Int -> Array (Array Int)
answeredByModify steps = ST.run do
  ref <- STRef.new (start unit)
  early <- STRef.modify (\s -> s { inner = s.inner { cells = fromMaybe s.inner.cells (Array.modifyAt 1 (_ + 1) s.inner.cells) } }) ref
  for_ steps \i -> STRef.modify (\s -> s { inner = s.inner { cells = fromMaybe s.inner.cells (Array.modifyAt (i `mod` 3) (_ + i) s.inner.cells) } }) ref
  late <- STRef.read ref
  pure [ early.inner.cells, late.inner.cells ]

answeredByWrite :: Array Int -> Array (Array Int)
answeredByWrite steps = ST.run do
  ref <- STRef.new (start unit)
  first <- STRef.write { inner: { cells: [ 0, 0, 2 ], total: 2 }, seen: [] } ref
  for_ steps \i -> STRef.modify (\s -> s { inner = s.inner { cells = fromMaybe s.inner.cells (Array.modifyAt (i `mod` 3) (_ + i) s.inner.cells) } }) ref
  last <- STRef.read ref
  pure [ first.inner.cells, last.inner.cells ]

seedKept :: Array Int -> Effect Unit
seedKept steps = do
  let seed = { inner: { cells: [ 1, 1, 1 ], total: 0 }, seen: [ 0 ] }
  folded <- foldM (\acc i -> pure acc { inner = acc.inner { cells = fromMaybe acc.inner.cells (Array.modifyAt (i `mod` 3) (_ + i) acc.inner.cells) }, seen = Array.snoc acc.seen i }) seed steps
  logShow folded.inner.cells
  logShow folded.seen
  logShow seed.inner.cells
  logShow seed.seen

main :: Effect Unit
main = do
  let steps = Array.range 1 6
  readTwice steps
  writtenSometimes steps
  writtenFromOutside steps
  readByAClosure steps
  logShow (answeredByModify steps)
  logShow (answeredByWrite steps)
  seedKept steps
  log "done"
