module Main where

import Prelude

import Control.Monad.Except.Trans (ExceptT, runExceptT, throwError, catchError)
import Control.Monad.State.Trans (StateT, evalStateT, execStateT, get, modify_, put)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Identity (Identity)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Console (log)

type Vm a = StateT { acc :: Int, steps :: Int } (ExceptT String Identity) a

step :: Int -> Vm Unit
step op
  | op == 13 = throwError "thirteen"
  | op `mod` 4 == 0 = catchError (if op > 50 then throwError "big" else modify_ \s -> s { acc = s.acc + op }) (\_ -> modify_ \s -> s { acc = s.acc - 1 })
  | otherwise = modify_ \s -> s { acc = s.acc * 3 `mod` 1009 + op, steps = s.steps + 1 }

run :: Int -> Int -> Array Int -> Vm Int
run i n ops
  | i >= n = do
      st <- get
      pure (st.acc + st.steps)
  | otherwise = case Array.index ops i of
      Just op -> do
        step op
        run (i + 1) n ops
      Nothing -> do
        st <- get
        put (st { steps = -1 })
        pure st.acc

counter :: Int -> StateT Int Identity Int
counter 0 = get
counter k = do
  modify_ (_ + k)
  counter (k - 1)

main :: Effect Unit
main = do
  let ops = Array.range 1 40 <#> \i -> (i * 7) `mod` 97
  let go n xs = unwrap (runExceptT (evalStateT (run 0 n xs) { acc: 1, steps: 0 }))
  log (show (go (Array.length ops) ops))
  log (show (go 60 ops))
  log (show (go 5 (ops <> [ 13 ])))
  log (show (go 3 [ 1, 13, 2 ]))
  log (show (unwrap (runExceptT (execStateT (run 0 50 ops) { acc: 1, steps: 0 }))))
  log (show (unwrap (evalStateT (counter 100) 0)))
