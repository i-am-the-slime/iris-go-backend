module Main where

import Prelude

import Control.Monad.State (get, put, runState)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (for, mapAccumL, traverse)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

type Drawn = { value :: Int, seed :: Int }

main :: Effect Unit
main = do
  size <- Ref.new 6 >>= Ref.read
  log "-- mapAccumL threads its accumulator and keeps every value"
  let numbered = mapAccumL (\next _ -> { accum: next * 3 + 1, value: next }) 1 (Array.replicate size unit)
  log (show numbered.value <> " " <> show numbered.accum)
  let offsets = mapAccumL (\total word -> { accum: total + CodeUnits.length word, value: total }) 0 [ "a", "bb", "ccc" ]
  log (show offsets.value <> " " <> show offsets.accum)
  let drawn = drawMany size 5
  log (show drawn.value <> " " <> show drawn.seed)
  log "-- a traversal in State labels each element with the count so far"
  log (show (runState (traverse label (Array.range 1 size)) 0))
  log "-- a traversal in Effect keeps each result"
  counter <- Ref.new 0
  doubled <- for (Array.range 1 size) \number -> do
    Ref.modify_ (_ + number) counter
    pure (number * 2)
  total <- Ref.read counter
  log (show doubled <> " " <> show total)
  log "-- Maybe and Either stop at the first failure"
  log (show (traverse (\number -> if number < 4 then Just (number * number) else Nothing) (Array.range 1 size)))
  log (show (traverse (\number -> if number < 10 then Just (number * number) else Nothing) (Array.range 1 size)))
  log (show (traverse (\number -> if number == 3 then Left ("three at " <> show number) else Right number) (Array.range 1 size)))
  log (show (traverse (\number -> if number > 100 then Left "big" else Right (number + 1)) (Array.range 1 size)))
  log "-- an empty array traverses to an empty array"
  let empty = Array.replicate (size - size) unit
  let counted = mapAccumL (\seen _ -> { accum: seen + 1, value: seen }) 7 empty
  log (show counted.value <> " " <> show counted.accum)
  log (show (runState (traverse label (Array.drop size (Array.range 1 size))) 0))
  nothing <- for empty \_ -> pure size
  log (show nothing)
  log (show (traverse (\_ -> Just size) empty) <> " " <> show (traverse (\_ -> Left "never" :: Either String Int) empty))
  where
  label number = do
    seen <- get
    put (seen + number)
    pure (seen * 10 + number)

-- | Like a generator that carries its seed along, `size` numbers drawn one after the other.
drawMany :: Int -> Int -> Drawn
drawMany count seed = do
  let drawn = mapAccumL drawOneMore seed (Array.replicate count unit)
  { value: Array.foldl (+) 0 drawn.value, seed: drawn.accum }
  where
  drawOneMore current _ = do
    let next = draw current
    { accum: next.seed, value: next.value }
  draw current = { value: current `mod` 7, seed: (current * 1103 + 12345) `mod` 65536 }
