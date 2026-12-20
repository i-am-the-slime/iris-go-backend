module Main where

import Prelude

import Control.Monad.Error.Class (catchError)
import Control.Monad.Reader (asks)
import Control.Monad.Rec.Class (Step(..), tailRecM)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, launchAff_)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref as Ref
import Yoga.Om (Om)
import Yoga.Om as Om

type Context = { step :: Int, label :: String, seen :: Ref.Ref Int }

scaled :: forall r. Int -> Om Context r Int
scaled i = do
  step <- asks _.step
  label <- asks _.label
  let a = i * step + 3
  let b = if a `mod` 7 == 0 then a / 7 else a + 1
  let c = if b `mod` 11 == 0 then b / 11 else b - 1
  pure ((c + (if label == "om" then 1 else 0) - a + i * step) `mod` 1009)

doubled :: forall r. Int -> Om Context r Int
doubled i = do
  x <- scaled i
  y <- scaled (i + 1)
  pure ((x + y) `mod` 1009)

noted :: forall r. Int -> Om Context r Unit
noted i = do
  label <- asks _.label
  when (label == "never" && i < 0) (Om.fatal "unreachable")

checked :: Int -> Om Context (odd :: Int) Int
checked i = do
  x <- scaled i
  if x == 1000 then Om.throw { odd: i } else pure x

recursed :: forall r. Int -> Int -> Om Context r Int
recursed 0 total = pure total
recursed n total = do
  x <- doubled n
  noted n
  recursed (n - 1) ((total + x) `mod` 1000003)

stepped :: forall r. Int -> Om Context r Int
stepped n = tailRecM step { i: 0, total: 0 }
  where
  step { i, total }
    | i >= n = pure (Done total)
    | otherwise = do
        x <- doubled i
        pure (Loop { i: i + 1, total: (total + x) `mod` 1000003 })

throwing :: Int -> Int -> Om Context (odd :: Int) Int
throwing 0 total = pure total
throwing n total = do
  x <- checked n
  throwing (n - 1) ((total + x) `mod` 1000003)

pausing :: forall r. Int -> Int -> Om Context r Int
pausing 0 total = pure total
pausing n total = do
  x <- doubled n
  when (n `mod` 1000 == 0) (delay (Milliseconds 1.0) # liftAff)
  seen <- asks _.seen
  Ref.modify_ (_ + 1) seen # liftEffect
  pausing (n - 1) ((total + x) `mod` 1000003)

runIn :: Context -> Om Context () Int -> Aff Int
runIn context = Om.runOm context { exception: \_ -> pure (-1) }

runChecked :: Context -> Om Context (odd :: Int) Int -> Aff Int
runChecked context = Om.runOm context { exception: \_ -> pure (-1), odd: \i -> pure (-1000 - i) }

main :: Effect Unit
main = launchAff_ do
  seen <- Ref.new 0 # liftEffect
  let context = { step: 3, label: "om", seen }
  runIn context (recursed 5000000 0) >>= show >>> log
  runIn context (stepped 2000000) >>= show >>> log
  runChecked context (throwing 2000000 0) >>= show >>> log
  runChecked context (throwing 100 0 `catchError` \_ -> pure 7) >>= show >>> log
  runIn context (pausing 5000 0) >>= show >>> log
  Ref.read seen # liftEffect >>= show >>> log
