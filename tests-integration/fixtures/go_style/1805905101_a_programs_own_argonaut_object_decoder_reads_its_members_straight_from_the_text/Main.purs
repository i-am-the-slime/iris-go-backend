module Main where

import Prelude

import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Decode.Class (class DecodeJson, JsonDecodeError(..), decodeJson, (.:), (.:?))
import Data.Argonaut.Decode.Parser (decodeJsonStringWith)
import Data.Either (Either(..))
import Data.Maybe (Maybe)
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object as FO

type Item = { sku :: String, quantity :: Int }

data Event
  = View String (Maybe Int)
  | Purchase Int (Array Item)

instance Show Event where
  show (View path duration) = "(View " <> show path <> " " <> show duration <> ")"
  show (Purchase order items) = "(Purchase " <> show order <> " " <> show items <> ")"

instance DecodeJson Event where
  decodeJson json = do
    object <- decodeJson json
    tag <- object .: "tag"
    case tag of
      "view" -> View <$> object .: "path" <*> object .:? "duration"
      "purchase" -> Purchase <$> object .: "order" <*> object .: "items"
      _ -> Left (TypeMismatch "Event")

-- | A decoder that does more with its object than look members up: it counts them.
newtype Bag = Bag { size :: Int, keys :: String }

instance Show Bag where
  show (Bag bag) = "(Bag " <> show bag <> ")"

instance DecodeJson Bag where
  decodeJson json = do
    object :: FO.Object Json <- decodeJson json
    pure (Bag { size: FO.size object, keys: stringify json })

type Page = { events :: Array Event, bags :: Array Bag }

decodePage :: Json -> Either JsonDecodeError Page
decodePage = decodeJson

decodeText :: String -> Either JsonDecodeError Page
decodeText = decodeJsonStringWith decodePage

main :: Effect Unit
main = do
  -- Members in any order, an unknown one skipped, a null and a missing optional, a repeated key.
  log $ show $ decodeText """{"bags":[{"b":1,"2":true,"a":[]}],"events":[{"path":"/a","tag":"view","duration":3},{"tag":"view","path":"/b","duration":null,"extra":{"x":[1]}},{"tag":"view","path":"/c"},{"tag":"purchase","order":7,"items":[{"sku":"s","quantity":2}],"order":8}]}"""
  -- A member the chosen branch never reads may hold anything.
  log $ show $ decodeText """{"bags":[],"events":[{"tag":"view","path":"/d","items":"not items","order":1.5}]}"""
  -- Text that does not decode gives argonaut's own errors.
  log $ show $ decodeText """{"bags":[],"events":[{"tag":"view","path":"/e","duration":"soon"}]}"""
  log $ show $ decodeText """{"bags":[],"events":[{"tag":"purchase","order":1}]}"""
  log $ show $ decodeText """{"bags":[],"events":[{"tag":"refund"}]}"""
  log $ show $ decodeText """{"bags":[[]],"events":[]}"""
