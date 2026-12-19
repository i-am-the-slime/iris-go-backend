module Main where

import Prelude

import Control.Monad.Error.Class (catchError)
import Control.Monad.Reader (ask, asks)
import Data.Array ((..))
import Data.Foldable (for_, sequence_, sum, traverse_)
import Data.Traversable (for, sequence, traverse)
import Effect (Effect)
import Effect.Aff (Milliseconds(..), delay, launchAff_)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref as Ref
import Yoga.Om (Om)
import Yoga.Om as Om

type Context = { step :: Int, seen :: Ref.Ref Int }

scaled :: forall r. Int -> Om Context r Int
scaled i = do
  { step } <- ask
  pure ((i * step) `mod` 1009)

counted :: forall r. Int -> Om Context r Unit
counted i = do
  seen <- asks _.seen
  Ref.modify_ (_ + i `mod` 7) seen # liftEffect

checked :: Int -> Om Context (tooLarge :: Int) Int
checked i = do
  step <- asks _.step
  if i == 5 then Om.throw { tooLarge: i } else pure (i * step)

checkedCounting :: Int -> Om Context (tooLarge :: Int) Unit
checkedCounting i = do
  counted i
  when (i == 4) (Om.throw { tooLarge: i })

delayed :: forall r. Int -> Om Context r Int
delayed i = do
  delay (Milliseconds 1.0) # liftAff
  counted i
  pure (i * 2)

pureChecks :: forall r. Int -> Om Context r Unit
pureChecks i = do
  step <- asks _.step
  when (i * step < 0) (Om.fatal "negative")

seenSoFar :: forall r. Om Context r Int
seenSoFar = asks _.seen >>= (Ref.read >>> liftEffect)

reset :: forall r. Om Context r Unit
reset = asks _.seen >>= (Ref.write 0 >>> liftEffect)

main :: Effect Unit
main = launchAff_ do
  seen <- Ref.new 0 # liftEffect
  let context = { step: 3, seen }
  let run om = Om.runOm context { exception: \_ -> pure (-1) } om
  let runChecked om = Om.runOm context { exception: \_ -> pure "exception", tooLarge: \i -> pure ("too large " <> show i) } om
  run (traverse scaled (1 .. 1000000) <#> sum) >>= show >>> log
  run (traverse scaled (1 .. 3000000) <#> sum) >>= show >>> log
  run (for (1 .. 1000) scaled <#> sum) >>= show >>> log
  run (sequence (map scaled (1 .. 1000)) <#> sum) >>= show >>> log
  run (traverse_ pureChecks (1 .. 3000000) $> 0) >>= show >>> log
  run (traverse_ counted (1 .. 1000000) *> seenSoFar) >>= show >>> log
  run (reset *> for_ (1 .. 1000) counted *> seenSoFar) >>= show >>> log
  run (reset *> sequence_ (map counted (1 .. 1000)) *> seenSoFar) >>= show >>> log
  runChecked (traverse checked (1 .. 10) <#> sum >>> show) >>= log
  runChecked (traverse checked (1 .. 4) <#> sum >>> show) >>= log
  runChecked ((traverse checked (1 .. 10) <#> sum) `catchError` (\_ -> pure (-7)) <#> show) >>= log
  runChecked (reset *> traverse_ checkedCounting (1 .. 10) *> pure "finished") >>= log
  run seenSoFar >>= show >>> log
  runChecked (reset *> (traverse_ checkedCounting (1 .. 10) `catchError` (\_ -> pure unit)) *> (seenSoFar <#> show)) >>= log
  run (reset *> traverse delayed (1 .. 5) >>= \doubled -> seenSoFar <#> \s -> sum doubled + s) >>= show >>> log
