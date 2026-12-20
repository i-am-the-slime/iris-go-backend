module Main where

import Prelude

import Control.Monad.Error.Class (catchError, throwError)
import Control.Monad.Reader (asks)
import Control.Monad.State (get, modify_)
import Control.Monad.Writer (censor, listen, tell)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Monoid.Additive (Additive(..))
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Control.Monad.Trans.Class (lift)
import Uncurried.RWSET (RWSET, runRWSET)

type Counted = RWSET { step :: Int } (Additive Int) Int String Aff

type Logged = RWSET { label :: String } (Array String) Int String Aff

counted :: Int -> Int -> Counted Int
counted 0 total = pure total
counted n total = do
  step <- asks _.step
  tell (Additive step)
  modify_ (_ + 1)
  counted (n - 1) (total + step)

logged :: Int -> Logged Int
logged 0 = get
logged n = do
  label <- asks _.label
  when (n `mod` 1000 == 0) (tell [ label <> show n ])
  modify_ (_ + n `mod` 3)
  logged (n - 1)

failing :: Int -> Logged Int
failing 0 = pure 0
failing n = do
  tell [ "at " <> show n ]
  when (n == 3) (throwError "three")
  failing (n - 1)

paused :: Int -> Logged Int
paused 0 = get
paused n = do
  tell [ show n ]
  when (n `mod` 2 == 0) (lift (delay (Milliseconds 1.0)))
  modify_ (_ + 1)
  paused (n - 1)

describe :: forall a. Show a => Int /\ Either String a /\ Array String -> String
describe (s /\ result /\ written) = show s <> " " <> show result <> " " <> show (Array.length written) <> " " <> show (Array.take 3 written)

main :: Effect Unit
main = launchAff_ do
  s /\ result /\ Additive w <- runRWSET { step: 3 } 0 (counted 1000000 0)
  log (show s <> " " <> show result <> " " <> show w)
  runRWSET { label: "n" } 0 (logged 100000) >>= describe >>> log
  runRWSET { label: "n" } 0 (failing 6) >>= describe >>> log
  runRWSET { label: "n" } 0 (failing 6 `catchError` \e -> tell [ "caught " <> e ] *> pure 9) >>= describe >>> log
  runRWSET { label: "n" } 0 (listen (logged 3000) <#> \(n /\ w) -> n + Array.length w) >>= describe >>> log
  runRWSET { label: "n" } 0 (censor (Array.take 2) (logged 5000)) >>= describe >>> log
  runRWSET { label: "n" } 10 (paused 6) >>= describe >>> log
