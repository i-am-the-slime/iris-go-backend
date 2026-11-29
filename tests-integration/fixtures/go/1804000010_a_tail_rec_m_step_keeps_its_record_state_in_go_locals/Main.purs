module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec, tailRecM)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..), fromMaybe)

type Machine = { counter :: Int, pointer :: Int, executed :: Int, outputs :: Int, checksum :: Int }

data Instruction = Add Int | Move Int | Output | JumpIfZero Int | JumpUnlessZero Int

run :: Array Instruction -> Machine
run program = ST.run do
  tape <- STArray.thaw (Array.replicate 300 0)
  tailRecM (step tape) { counter: 0, pointer: 0, executed: 0, outputs: 0, checksum: 0 }
  where
  step :: forall r. STArray r Int -> Machine -> ST r (Step Machine Machine)
  step tape machine = case Array.index program machine.counter of
    Nothing -> pure (Done machine)
    Just instruction -> Loop <$> execute tape instruction machine { counter = machine.counter + 1, executed = machine.executed + 1 }

execute :: forall r. STArray r Int -> Instruction -> Machine -> ST r Machine
execute tape instruction machine = case instruction of
  Add amount -> do
    _ <- STArray.modify machine.pointer (\cell -> (cell + amount) `mod` 256) tape
    pure machine
  Move distance -> pure machine { pointer = machine.pointer + distance }
  Output -> currentCell <#> \cell -> machine { outputs = machine.outputs + 1, checksum = machine.checksum * 31 + cell }
  JumpIfZero partner -> currentCell <#> \cell -> if cell == 0 then machine { counter = partner + 1 } else machine
  JumpUnlessZero partner -> currentCell <#> \cell -> if cell /= 0 then machine { counter = partner + 1 } else machine
  where
  currentCell = fromMaybe 0 <$> STArray.peek machine.pointer tape

digitSum :: Int -> Int
digitSum = tailRec go <<< { rest: _, sum: 0 }
  where
  go state
    | state.rest == 0 = Done state.sum
    | otherwise = Loop { rest: state.rest / 10, sum: state.sum + state.rest `mod` 10 }

main :: { checksum :: Int, digits :: Int }
main = { checksum: (run [ Add 3, JumpIfZero 7, Move 1, Add 2, Output, Move (-1), Add (-1), JumpUnlessZero 1 ]).checksum, digits: digitSum 9071503 }
