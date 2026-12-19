module Main where

import Prelude

import Control.Monad.Error.Class (catchError)
import Control.Monad.Reader (ask, asks)
import Control.Monad.Rec.Class (Step(..), tailRecM)
import Data.Array ((..))
import Data.Foldable (sum)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Milliseconds(..), delay, launchAff_)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref as Ref
import Yoga.Om (Om)
import Yoga.Om as Om

type Context = { step :: Int, label :: String, seen :: Ref.Ref Int }

counted :: forall r. Int -> Int -> Om Context r Int
counted 0 total = pure total
counted n total = do
  { step } <- ask
  counted (n - 1) (total + step)

scaled :: forall r. Int -> Om Context r Int
scaled i = do
  step <- asks _.step
  label <- asks _.label
  let a = i * step + 3
  let b = if a `mod` 7 == 0 then a / 7 else a + 1
  let c = if b `mod` 11 == 0 then b / 11 else b - 1
  pure ((c + (if label == "om" then 1 else 0) - a + i * step) `mod` 1009)

recursed :: Int -> Int -> Om Context () Int
recursed 0 total = pure total
recursed n total = do
  x <- scaled n
  recursed (n - 1) ((total + x) `mod` 1000003)

stepped :: Int -> Om Context () Int
stepped n = tailRecM step { i: 0, total: 0 }
  where
  step { i, total }
    | i >= n = pure (Done total)
    | otherwise = do
        x <- scaled i
        pure (Loop { i: i + 1, total: (total + x) `mod` 1000003 })

recovered :: Int -> Om Context (odd :: Int) Int
recovered n = tailRecM step { i: 0, total: 0 }
  where
  step { i, total }
    | i >= n = pure (Done total)
    | otherwise = do
        x <- (if i `mod` 3 == 0 then Om.throw { odd: i } else scaled i) `catchError` \_ -> pure 100
        pure (Loop { i: i + 1, total: (total + x) `mod` 1000003 })

delayed :: Int -> Om Context () Int
delayed n = tailRecM step 0
  where
  step i
    | i >= n = asks _.seen >>= (Ref.read >>> liftEffect) <#> Done
    | otherwise = do
        delay (Milliseconds 1.0) # liftAff
        seen <- asks _.seen
        Ref.modify_ (_ + i) seen # liftEffect
        pure (Loop (i + 1))

traversed :: Int -> Om Context () Int
traversed n = traverse scaled (1 .. n) <#> sum

failing :: Int -> Om Context (tooLarge :: Int) Int
failing n = do
  x <- counted n 0
  if x > 100 then Om.throw { tooLarge: x } else pure x

main :: Effect Unit
main = launchAff_ do
  seen <- Ref.new 0 # liftEffect
  let context = { step: 3, label: "om", seen }
  let run om = Om.runOm context { exception: \_ -> pure (-1) } om
  run (counted 1000000 0) >>= show >>> log
  run (recursed 4000000 0) >>= show >>> log
  run (stepped 1000000) >>= show >>> log
  Om.runOm context { exception: \_ -> pure (-1), odd: \_ -> pure (-2) } (recovered 300000) >>= show >>> log
  run (delayed 5) >>= show >>> log
  run (traversed 20000) >>= show >>> log
  Om.runOm context { exception: \_ -> pure "exception", tooLarge: \x -> pure ("too large " <> show x) } (failing 10 <#> show) >>= log
  Om.runOm context { exception: \_ -> pure "exception", tooLarge: \x -> pure ("too large " <> show x) } (failing 50 <#> show) >>= log
