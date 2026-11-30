module Main where

import Prelude

import Control.Monad (when)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

data Event
  = Open Int
  | Deposit Int Int
  | Withdraw Int Int
  | Transfer Int Int Int
  | Freeze Int
  | Close Int

data Refusal = NoSuchAccount | AlreadyOpen | AccountFrozen | Insufficient | InvalidAmount | NotEmpty

describe :: Refusal -> String
describe = case _ of
  NoSuchAccount -> "no such account"
  AlreadyOpen -> "already open"
  AccountFrozen -> "frozen"
  Insufficient -> "insufficient funds"
  InvalidAmount -> "invalid amount"
  NotEmpty -> "not empty"

type Ledger =
  { balances :: Map Int Int
  , frozen :: Map Int Boolean
  , movements :: Map Int Int
  , refusals :: Map String Int
  }

post :: Event -> Ledger -> Either Refusal Ledger
post event ledger = case event of
  Open account
    | Map.member account ledger.balances -> Left AlreadyOpen
    | otherwise -> Right ledger { balances = Map.insert account 0 ledger.balances }
  Deposit account amount -> do
    validAmount amount
    balance <- active account
    pure (moved account (balance + amount) ledger)
  Withdraw account amount -> do
    validAmount amount
    balance <- active account
    covered amount balance
    pure (moved account (balance - amount) ledger)
  Transfer from to amount -> do
    validAmount amount
    fromBalance <- active from
    toBalance <- active to
    covered amount fromBalance
    pure (moved to (toBalance + amount) (moved from (fromBalance - amount) ledger))
  Freeze account -> do
    _ <- active account
    pure ledger { frozen = Map.insert account true ledger.frozen }
  Close account -> do
    balance <- active account
    when (balance /= 0) (Left NotEmpty)
    pure ledger { balances = Map.delete account ledger.balances, movements = Map.delete account ledger.movements }
  where
  active account = case Map.lookup account ledger.balances of
    Nothing -> Left NoSuchAccount
    Just balance
      | Map.member account ledger.frozen -> Left AccountFrozen
      | otherwise -> Right balance
  covered amount balance = when (balance < amount) (Left Insufficient)
  validAmount amount = when (amount <= 0) (Left InvalidAmount)

moved :: Int -> Int -> Ledger -> Ledger
moved account balance ledger = ledger
  { balances = Map.insert account balance ledger.balances
  , movements = Map.insertWith (+) account 1 ledger.movements
  }

record :: Ledger -> Event -> Ledger
record ledger event = case post event ledger of
  Left refusal -> ledger { refusals = Map.insertWith (+) (describe refusal) 1 ledger.refusals }
  Right posted -> posted

eventAt :: Int -> Event
eventAt i = do
  let account = (i * 7) `mod` 40
  let other = (i * 11) `mod` 40
  let amount = (i * 13) `mod` 90 - 10
  if i `mod` 1009 == 0 then Freeze account else case i `mod` 23 of
    1 -> Close account
    k | k < 4 -> Open account
      | k < 10 -> Deposit account amount
      | k < 16 -> Withdraw account amount
      | otherwise -> Transfer account other amount

summary :: Ledger -> String
summary ledger = Array.intercalate "\n"
  [ "  balances " <> show (Map.toUnfoldable ledger.balances :: Array (Tuple Int Int))
  , "  frozen " <> show (Map.size ledger.frozen)
  , "  movements of 7 " <> show (Map.lookup 7 ledger.movements)
  , "  refusals " <> show (Map.toUnfoldable ledger.refusals :: Array (Tuple String Int))
  ]

empty :: Ledger
empty = { balances: Map.empty, frozen: Map.empty, movements: Map.empty, refusals: Map.empty }

main :: Effect Unit
main = do
  log "-- a few events"
  log (summary (foldl record empty (map eventAt (Array.range 1 30))))
  log "-- many events"
  log (summary (foldl record empty (map eventAt (Array.range 1 30000))))
