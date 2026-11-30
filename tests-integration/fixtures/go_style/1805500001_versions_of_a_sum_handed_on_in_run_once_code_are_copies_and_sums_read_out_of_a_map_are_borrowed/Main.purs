module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Data.Maybe (fromMaybe)

data Machine = Idle (Map Int Int) | Running (Map Int Int) Int

bump :: Int -> Machine -> Machine
bump i = case _ of
  Idle m -> Running (Map.insert (i `mod` 7) i m) 1
  Running m n -> if n > 2 then Idle (Map.delete (i `mod` 7) m) else Running (Map.insert (i `mod` 5) n m) (n + 1)

grow :: Map Int Machine -> Int -> Map Int Machine
grow machines i = Map.alter (\current -> Just (bumpOr current)) (i `mod` 4) machines
  where
  bumpOr = case _ of
    Nothing -> Idle (Map.singleton i i)
    Just machine -> bump i machine

sizeOf :: Machine -> Int
sizeOf = case _ of
  Idle m -> Map.size m
  Running m _ -> Map.size m

report :: Int -> Map Int Machine -> String
report key machines = case Map.lookup key machines of
  Just (Idle m) -> "idle " <> show (Map.size m) <> " " <> show (Map.lookup 3 m)
  Just (Running m n) -> "running " <> show n <> " " <> show (Map.size m) <> " " <> show (Map.lookup 3 m)
  Nothing -> "none"

run :: Map Int Machine -> Int -> Int -> Map Int Machine
run machines from to = foldl grow machines (Array.range from to)

describe :: Machine -> String
describe = case _ of
  Idle m -> "idle " <> show (Map.size m)
  Running m n -> "running " <> show n <> " " <> show (Map.size m)

data Event = Deposited Int Int | Withdrew Int Int | Froze | Thawed

data Account
  = Active { balances :: Map Int Int, overdrafts :: Map Int Int }
  | Frozen { balances :: Map Int Int, reason :: String }

applyEvent :: Account -> Event -> Account
applyEvent account event = case account, event of
  Active state, Deposited who amount -> Active state { balances = Map.insertWith (+) who amount state.balances }
  Active state, Withdrew who amount -> do
    let balance = fromMaybe 0 (Map.lookup who state.balances)
    if balance >= amount then Active state { balances = Map.insert who (balance - amount) state.balances }
    else Active state { overdrafts = Map.insertWith (+) who 1 state.overdrafts }
  Active state, Froze -> Frozen { balances: state.balances, reason: "audit" }
  Frozen state, Thawed -> Active { balances: state.balances, overdrafts: Map.empty }
  _, _ -> account

eventAt :: Int -> Event
eventAt i
  | i == 2900 = Froze
  | i `mod` 3 == 0 = Withdrew ((i * 31) `mod` 200) (i `mod` 50)
  | otherwise = Deposited ((i * 17) `mod` 200) (i `mod` 100)

describeAccount :: Account -> String
describeAccount = case _ of
  Active state -> "active " <> show (Map.size state.balances) <> " " <> show (Map.lookup 42 state.balances) <> " " <> show (Map.size state.overdrafts)
  Frozen state -> "frozen " <> show (Map.size state.balances) <> " " <> state.reason

main :: Effect Unit
main = do
  log "-- a ledger audited halfway keeps that version while the second half runs on a copy"
  let opening = Active { balances: Map.empty, overdrafts: Map.empty }
  let audited = foldl (\account i -> applyEvent account (eventAt i)) opening (Array.range 1 1500)
  let final = foldl (\account i -> applyEvent account (eventAt i)) audited (Array.range 1501 3000)
  log (describeAccount audited)
  log (describeAccount final)
  log "-- machines kept as the values of a map, changed by alter and read by lookups"
  let machines = run Map.empty 1 200
  log (report 1 machines)
  log (report 2 machines)
  log (report 9 machines)
  log "-- a machine run on from a version that is read again afterwards"
  let start = bump 3 (bump 2 (Idle Map.empty))
  log (describe start)
  let halfway = foldl (\machine i -> bump i machine) start (Array.range 1 100)
  let ended = foldl (\machine i -> bump i machine) halfway (Array.range 101 200)
  log (describe ended)
  log (describe halfway)
  log (describe start)
