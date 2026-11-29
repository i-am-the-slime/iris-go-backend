module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)

type Machine = { counter :: Int, pointer :: Int, executed :: Int, checksum :: Int }

data Instruction = Add Int | Move Int | Mark | JumpIfZero Int | JumpUnlessZero Int

main :: Effect Unit
main = do
  log "-- a step that reads and writes an STArray, with a Loop in each of its branches"
  log (showMachine (runProgram [ Add 3, JumpIfZero 6, Move 1, Add 2, Move (-1), Add (-1), JumpUnlessZero 1, Move 1, Mark, Add 1, Mark ]))
  log (showMachine (runProgram []))
  log "-- Done carries the value the loop computes"
  log (show (firstSquareAbove 2000))
  log (show (collatzSteps 27))
  log "-- ten million steps run in constant stack"
  log (show (countTo 10000000))

showMachine :: Machine -> String
showMachine machine = show machine.counter <> " " <> show machine.pointer <> " " <> show machine.executed <> " " <> show machine.checksum

runProgram :: Array Instruction -> Machine
runProgram program = ST.run do
  tape <- STArray.thaw (Array.replicate 8 0)
  tailRecM (step tape) { counter: 0, pointer: 0, executed: 0, checksum: 0 }
  where
  step :: forall r. STArray r Int -> Machine -> ST r (Step Machine Machine)
  step tape machine = case Array.index program machine.counter of
    Nothing -> pure (Done machine)
    Just instruction -> do
      let next = machine { counter = machine.counter + 1, executed = machine.executed + 1 }
      case instruction of
        Add amount -> do
          _ <- STArray.modify machine.pointer (_ + amount) tape
          pure (Loop next)
        Move distance -> pure (Loop next { pointer = machine.pointer + distance })
        Mark -> do
          cell <- currentCell
          pure (Loop next { checksum = machine.checksum * 31 + cell })
        JumpIfZero target -> do
          cell <- currentCell
          pure (Loop (if cell == 0 then next { counter = target } else next))
        JumpUnlessZero target -> do
          cell <- currentCell
          if cell /= 0 then pure (Loop next { counter = target }) else pure (Loop next)
    where
    currentCell = fromMaybe 0 <$> STArray.peek machine.pointer tape

firstSquareAbove :: Int -> Int
firstSquareAbove limit = ST.run (tailRecM search 0)
  where
  search :: forall r. Int -> ST r (Step Int Int)
  search candidate
    | candidate * candidate > limit = pure (Done candidate)
    | otherwise = pure (Loop (candidate + 1))

collatzSteps :: Int -> Int
collatzSteps start = ST.run do
  seen <- STArray.new
  tailRecM (collatz seen) start
  where
  collatz :: forall r. STArray r Int -> Int -> ST r (Step Int Int)
  collatz seen value = do
    count <- STArray.push value seen
    if value == 1 then pure (Done (count - 1))
    else if value `mod` 2 == 0 then pure (Loop (value / 2))
    else pure (Loop (3 * value + 1))

countTo :: Int -> Int
countTo limit = ST.run do
  cells <- STArray.thaw [ 0 ]
  tailRecM (\index -> if index >= limit then Done <<< fromMaybe 0 <$> STArray.peek 0 cells else STArray.modify 0 (_ + 2) cells $> Loop (index + 1)) 0
