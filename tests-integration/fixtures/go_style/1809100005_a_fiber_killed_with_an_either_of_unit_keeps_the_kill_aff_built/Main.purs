module Main where

import Prelude

import Data.Either (Either(..), isLeft)
import Effect (Effect)
import Effect.Aff (Milliseconds(..), delay, forkAff, joinFiber, killFiber, launchAff_, throwError, try)
import Effect.Class.Console (log, logShow)
import Effect.Exception (error, message)

-- | aff's own tests: joining a fiber that throws, and killing one, read the Fiber record whose
-- | kill Aff builds, which calls back with an Either Error Unit.
main :: Effect Unit
main = launchAff_ do
  thrower <- forkAff do
    delay (Milliseconds 5.0)
    throwError (error "Nope.")
  joined <- try (joinFiber thrower)
  logShow (isLeft joined)
  sleeper <- forkAff do
    delay (Milliseconds 1000.0)
    pure "woke"
  killFiber (error "Stop.") sleeper
  killed <- try (joinFiber sleeper)
  case killed of
    Left err -> log ("killed: " <> message err)
    Right value -> log value
  quick <- forkAff (pure 42)
  logShow =<< joinFiber quick
