module Main where

import Prelude

import Effect (Effect)
import Effect.Ref as Ref
import Trigger (parseTrigger)

main :: Effect String
main = do
  seen <- Ref.new 0
  Ref.write 1 seen
  parseTrigger "{\"eventId\":\"e1\",\"ref\":\"main\"}"
