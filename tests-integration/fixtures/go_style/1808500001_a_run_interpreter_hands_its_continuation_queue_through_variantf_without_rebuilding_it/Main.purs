module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldM)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Run (Run)
import Run as Run
import Run.State (STATE)
import Run.State as State
import Type.Proxy (Proxy(..))
import Type.Row (type (+))

-- `foldM` binds every command onto one queue of continuations, and every effect the
-- interpreters handle passes that queue through `VariantF`'s erased `map` and back:
-- 40,000 commands finish at once only when the queue is not rebuilt at every step.
main :: Effect Unit
main = do
  let total /\ largest = Array.range 1 commandCount # tally # countWithState # State.runState 0 # Run.extract
  log ("total: " <> show total)
  log ("largest remainder: " <> show largest)
  where
  commandCount = 40000

data CounterF a
  = Bump Int a
  | ReadCount (Int -> a)

derive instance Functor CounterF

type COUNTER r = (counter :: CounterF | r)

_counter :: Proxy "counter"
_counter = Proxy

bump :: forall r. Int -> Run (COUNTER + r) Unit
bump amount = Run.lift _counter (Bump amount unit)

readCount :: forall r. Run (COUNTER + r) Int
readCount = Run.lift _counter (ReadCount identity)

tally :: forall r. Array Int -> Run (COUNTER + r) Int
tally = foldM bumpAndRemember 0
  where
  bumpAndRemember largest amount = do
    bump amount
    count <- readCount
    pure (max largest (count `mod` 1000))

countWithState :: forall r. Run (COUNTER + STATE Int + r) ~> Run (STATE Int + r)
countWithState = Run.interpret (Run.on _counter handleCounter Run.send)
  where
  handleCounter :: CounterF ~> Run (STATE Int + r)
  handleCounter = case _ of
    Bump amount next -> State.modify (_ + amount) $> next
    ReadCount reply -> State.get <#> reply
