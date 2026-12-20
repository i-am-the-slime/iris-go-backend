module Main where

import Prelude

import Control.Monad.Error.Class (catchError)
import Control.Monad.Reader (asks)
import Data.Array ((..))
import Data.Foldable (foldM, foldl)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, launchAff_)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref as Ref
import Yoga.Om (Om)
import Yoga.Om as Om

type Context = { step :: Int, seen :: Ref.Ref Int }

added :: forall r. Int -> Int -> Om Context r Int
added total x = do
  step <- asks _.step
  pure ((total + x * step) `mod` 1000003)

checked :: Int -> Int -> Om Context (tooLarge :: Int) Int
checked total x = do
  step <- asks _.step
  if x == 500 then Om.throw { tooLarge: total } else pure ((total + x * step) `mod` 1000003)

delayed :: forall r. Int -> Int -> Om Context r Int
delayed total x = do
  when (x `mod` 50 == 0) (delay (Milliseconds 1.0) # liftAff)
  seen <- asks _.seen
  Ref.modify_ (_ + 1) seen # liftEffect
  pure (total + x)

withLets :: forall r. Array Int -> Om Context r Int
withLets = foldl (\acc x -> let doubled = x * 2 in acc >>= \total -> added total doubled) (pure 0)

reversed :: forall r. Array Int -> Om Context r Int
reversed = foldl (\acc x -> added 0 x *> acc) (pure 1)

runIn :: Context -> Om Context () Int -> Aff Int
runIn context = Om.runOm context { exception: \_ -> pure (-1) }

runChecked :: Context -> Om Context (tooLarge :: Int) Int -> Aff Int
runChecked context = Om.runOm context { exception: \_ -> pure (-1), tooLarge: \total -> pure (-1000 - total) }

main :: Effect Unit
main = launchAff_ do
  seen <- Ref.new 0 # liftEffect
  let context = { step: 3, seen }
  runIn context (foldM added 0 (1 .. 1000000)) >>= show >>> log
  runIn context (withLets (1 .. 1000000)) >>= show >>> log
  runIn context (reversed (1 .. 10000)) >>= show >>> log
  runChecked context (foldM checked 0 (1 .. 1000)) >>= show >>> log
  runChecked context (foldM checked 0 (1 .. 1000) `catchError` \_ -> foldM checked 0 (1 .. 400)) >>= show >>> log
  runIn context (foldM delayed 0 (1 .. 300)) >>= show >>> log
  Ref.read seen # liftEffect >>= show >>> log
