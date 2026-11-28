module Main where

import Prelude

import Data.Array as Array
import Data.Int.Bits (shl, xor, zshr)
import Data.String as String
import Data.Traversable (mapAccumL, traverse)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

data Kind = Deposit | Withdrawal | Transfer String

type Transaction = { kind :: Kind, account :: String, cents :: Int }

type Drawn a = { value :: a, seed :: Int }

nextState :: Int -> Int
nextState x0 = do
  let x1 = low32Bits (x0 `xor` (x0 `shl` 13))
  let x2 = x1 `xor` (x1 `zshr` 17)
  low32Bits (x2 `xor` (x2 `shl` 5))
  where
  low32Bits x = (x `shl` 32) `zshr` 32

draw :: Int -> Int -> Drawn Int
draw bound seed = do
  let next = nextState seed
  { value: (next `zshr` 1) `mod` bound, seed: next }

randomTransaction :: Int -> Drawn Transaction
randomTransaction seed = do
  let kind = draw 10 seed
  let account = draw 2000 kind.seed
  let cents = draw 1000 account.seed
  let transaction = { kind: Deposit, account: show account.value, cents: cents.value + 1 }
  if kind.value < 4 then { value: transaction, seed: cents.seed }
  else if kind.value < 7 then { value: transaction { kind = Withdrawal }, seed: cents.seed }
  else { value: transaction { kind = Transfer "x" }, seed: cents.seed }

drawMany :: forall a. Int -> (Int -> Drawn a) -> Int -> Drawn (Array a)
drawMany count generate seed = do
  let drawn = mapAccumL drawOneMore seed (Array.replicate count unit)
  { value: drawn.value, seed: drawn.accum }
  where
  drawOneMore current _ = do
    let next = generate current
    { accum: next.seed, value: next.value }

type Counter = { count :: Int, longest :: String, total :: Int }

newtype Backward a = Backward (Counter -> { state :: Counter, value :: a })

runBackward :: forall a. Backward a -> Counter -> { state :: Counter, value :: a }
runBackward (Backward run) = run

instance Functor Backward where
  map function (Backward run) = Backward \state -> do
    let ran = run state
    { state: ran.state, value: function ran.value }

instance Apply Backward where
  apply (Backward function) (Backward argument) = Backward \state -> do
    let later = argument state
    let earlier = function later.state
    { state: earlier.state, value: earlier.value later.value }

instance Applicative Backward where
  pure value = Backward \state -> { state, value }

numbered :: String -> Backward String
numbered label = Backward \state -> do
  let longest = if String.length label > String.length state.longest then label else state.longest
  { state: { count: state.count + 1, longest, total: state.total + String.length label }, value: label <> show state.count }

transfers :: Array Transaction -> Int
transfers = Array.length <<< Array.filter isTransfer
  where
  isTransfer { kind: Transfer _ } = true
  isTransfer _ = false

main :: Effect Unit
main = do
  zero <- Ref.read =<< Ref.new 0
  let count = 4000000 + zero
  let drawn = drawMany count randomTransaction 31
  log (show (Array.length drawn.value) <> " " <> show drawn.seed <> " " <> show (transfers drawn.value))
  log (show (map _.account (Array.take 3 drawn.value)))
  let start = { count: zero, longest: "", total: zero }
  let labels = Array.replicate count "x" <> [ "yy" ]
  let ran = runBackward (traverse numbered labels) start
  log (show ran.state <> " " <> show (Array.take 2 ran.value) <> " " <> show (Array.drop (count - 1) ran.value))
  let few = runBackward (traverse numbered [ "a", "bb", "c" ]) start
  log (show few.state <> " " <> show few.value)
