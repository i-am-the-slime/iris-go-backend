module Main where

import Prelude

import Control.Monad.State.Class (class MonadState, get, put)
import Control.Monad.State.Trans (StateT, runStateT)
import Data.Identity (Identity(..))
import Data.Newtype (class Newtype, unwrap)
import Data.Tuple (Tuple(..))

newtype Counter a = Counter (StateT Int Identity a)
  derive newtype (Functor, Apply, Applicative, Bind, Monad, MonadState)

newtype Tally a = Tally (StateT Int Identity a)
  derive (Functor, Apply, Applicative, Bind, Monad) via (StateT Int Identity)
  derive (MonadState) via (StateT Int Identity)

tick :: Counter Int
tick = do
  count <- get
  put (count + 1)
  pure count

tock :: Tally Int
tock = do
  count <- get
  put (count + 10)
  pure count

ticked :: Int
ticked = case unwrap (runStateT (case tick *> tick of Counter state -> state) 5) of
  Tuple _ count -> count

tocked :: Int
tocked = case unwrap (runStateT (case tock *> tock of Tally state -> state) 5) of
  Tuple _ count -> count
