module Main where

import Prelude

import Control.Alt ((<|>))
import Control.Parallel (parallel, sequential)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), bracket, delay, launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref (Ref)
import Effect.Ref as Ref

-- | An alternative whose first operand succeeds synchronously kills the others before they start,
-- | and one whose operands wait kills the losers once the winner is known.
main :: Effect Unit
main = launchAff_ do
  ref <- Ref.new "" # liftEffect
  first <- sequential $ parallel (tracked ref "foo") <|> parallel (tracked ref "bar") <|> parallel (tracked ref "baz")
  synchronous <- Ref.read ref # liftEffect
  log (first <> " " <> synchronous)
  Ref.write "" ref # liftEffect
  winner <- sequential $ parallel (delay (Milliseconds 20.0) *> tracked ref "slow") <|> parallel (delay (Milliseconds 5.0) *> tracked ref "fast")
  waited <- Ref.read ref # liftEffect
  log (winner <> " " <> waited)

tracked :: Ref String -> String -> Aff String
tracked ref s =
  bracket
    (pure unit)
    (\_ -> Ref.modify_ (_ <> "released" <> s) ref # liftEffect)
    (\_ -> (Ref.modify_ (_ <> s) ref # liftEffect) $> s)
