module Main where

import Prelude

import Control.Monad.Error.Class (catchError)
import Control.Monad.Reader (asks)
import Control.Monad.Rec.Class (Step(..), tailRecM)
import Data.Array ((..))
import Data.Either (either)
import Data.Foldable (sum)
import Data.String as String
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, forkAff, joinFiber, killFiber, launchAff_)
import Effect.Aff as Aff
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Exception (error, throwException)
import Effect.Ref as Ref
import Yoga.Om (Om)
import Yoga.Om as Om

type Context = { seen :: Ref.Ref Int, label :: String }

record :: forall r. String -> Om Context r Unit
record message = do
  seen <- asks _.seen
  Ref.modify_ (_ + 1) seen # liftEffect
  label <- asks _.label
  log (label <> ": " <> message) # liftEffect

counted :: forall r. Int -> Om Context r Int
counted n = tailRecM step { i: 0, total: 0 }
  where
  step { i, total }
    | i >= n = pure (Done total)
    | otherwise = do
        seen <- asks _.seen
        Ref.modify_ (_ + 1) seen # liftEffect
        pure (Loop { i: i + 1, total: total + i `mod` 7 })

exploding :: forall r. Om Context r Int
exploding = do
  record "before the exception"
  (throwException (error "boom") :: Effect Unit) # liftEffect
  record "after the exception"
  pure 1

classify :: Int -> Om Context (odd :: Int, big :: String) Int
classify i = do
  when (i `mod` 2 == 1) (Om.throw { odd: i })
  when (i > 6) (Om.throw { big: show i })
  delay (Milliseconds 1.0) # liftAff
  pure (i * 10)

handled :: Int -> Om Context () Int
handled i = classify i
  # Om.onError @"odd" (\odd -> pure (odd + 1000))
  # Om.mapError @"big" @"large" (_ <> "!")
  # Om.handleErrors { large: \text -> pure (-1 * (1 + (if text == "8!" then 8 else 0))) }

seenSoFar :: forall r. Om Context r Int
seenSoFar = asks _.seen >>= (Ref.read >>> liftEffect)

runIn :: Context -> Om Context () Int -> Aff Int
runIn context = Om.runOm context { exception: \e -> pure (-(String.length (Aff.message e))) }

main :: Effect Unit
main = launchAff_ do
  seen <- Ref.new 0 # liftEffect
  let context = { seen, label: "om" }
  let run = runIn context
  run (counted 200000) >>= show >>> log
  run seenSoFar >>= show >>> log
  run (exploding # Om.handleErrors { exception: \e -> do
      record ("caught " <> Aff.message e)
      pure 2 }) >>= show >>> log
  run (exploding `catchError` \_ -> pure 3) >>= show >>> log
  run exploding >>= show >>> log
  run (traverseHandled (0 .. 9)) >>= show >>> log
  fiber <- forkAff (run (record "started" *> liftAff (delay (Milliseconds 50.0)) *> record "never" *> pure 0))
  delay (Milliseconds 5.0)
  killFiber (error "stopped") fiber
  joined <- Aff.attempt (joinFiber fiber)
  log (either (\e -> "killed: " <> Aff.message e) show joined)
  run (Om.inParallel [ classify 2 # Om.handleErrors { odd: \_ -> pure 0, big: \_ -> pure 0 }, handled 4, handled 3 ] <#> sum) >>= show >>> log
  run seenSoFar >>= show >>> log
  where
  traverseHandled xs = sum <$> traverse handled xs
