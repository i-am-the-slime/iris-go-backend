module Trigger where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Ref as Ref
import Yoga.JSON (readJSON_)

type TriggerResponse = { eventId :: String, ref :: String }

parseTrigger :: String -> Effect String
parseTrigger text = do
  counter <- Ref.new 0
  Ref.modify_ (_ + 1) counter
  pure case readJSON_ text :: _ TriggerResponse of
    Just response -> response.eventId <> "@" <> response.ref
    Nothing -> "bad"
