module Main where

import Prelude

import Control.Monad.Error.Class (catchError)
import Control.Monad.Reader (asks)
import Data.Array ((..))
import Data.Array as Array
import Data.Foldable (sum)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, launchAff_)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref as Ref
import Yoga.Om (Om)
import Yoga.Om as Om

type Context = { step :: Int, seen :: Ref.Ref Int }

scaled :: forall r. Int -> Om Context r Int
scaled i = do
  step <- asks _.step
  pure ((i * step) `mod` 1009)

checked :: Int -> Om Context (tooLarge :: Int) Int
checked i = do
  step <- asks _.step
  if i == 700 then Om.throw { tooLarge: i } else pure (i * step)

delayed :: forall r. Int -> Om Context r Int
delayed i = do
  when (i `mod` 100 == 0) (delay (Milliseconds 1.0) # liftAff)
  seen <- asks _.seen
  Ref.modify_ (_ + 1) seen # liftEffect
  pure (i + 1)

twice :: forall r. Om Context r String
twice = do
  let built = traverse scaled (1 .. 100000)
  first <- built
  second <- built
  extended <- traverse scaled (1 .. 3) <#> (first <> _)
  pure (show (first == second) <> " " <> show (Array.length extended) <> " " <> show (Array.take 3 (Array.drop 99999 extended)) <> " " <> show (Array.length first))

runIn :: Context -> Om Context () String -> Aff String
runIn context = Om.runOm context { exception: \_ -> pure "exception" }

runChecked :: Context -> Om Context (tooLarge :: Int) String -> Aff String
runChecked context = Om.runOm context { exception: \_ -> pure "exception", tooLarge: \i -> pure ("too large " <> show i) }

main :: Effect Unit
main = launchAff_ do
  seen <- Ref.new 0 # liftEffect
  let context = { step: 3, seen }
  runIn context (traverse scaled (1 .. 1000000) <#> sum >>> show) >>= log
  runIn context twice >>= log
  runChecked context (traverse checked (1 .. 1000) <#> sum >>> show) >>= log
  runChecked context ((traverse checked (1 .. 1000) <#> sum >>> show) `catchError` \_ -> traverse checked (1 .. 600) <#> Array.length >>> show) >>= log
  runIn context (traverse delayed (1 .. 1000) <#> \values -> show (sum values) <> " " <> show (Array.length values)) >>= log
  Ref.read seen # liftEffect >>= show >>> log
