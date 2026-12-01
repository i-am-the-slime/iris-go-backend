module Main where

import Prelude

import Data.Argonaut.Core (Json, toObject, toString, toNumber)
import Data.Argonaut.Decode.Class (class DecodeJson, JsonDecodeError(..), decodeJson)
import Data.Argonaut.Decode.Parser (decodeJsonStringWith)
import Data.Either (Either(..))
import Data.Maybe (Maybe, maybe)
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object as FO

type Item = { sku :: String, quantity :: Int, price :: Number, note :: Maybe String }

data Shape = Circle Number | Square Number

instance Show Shape where
  show (Circle radius) = "(Circle " <> show radius <> ")"
  show (Square side) = "(Square " <> show side <> ")"

instance DecodeJson Shape where
  decodeJson json = do
    object <- maybe (Left (TypeMismatch "Object")) Right (toObject json)
    kind <- field "kind" toString object
    size <- field "size" toNumber object
    case kind of
      "circle" -> Right (Circle size)
      "square" -> Right (Square size)
      _ -> Left (TypeMismatch "Shape")
    where
    field :: forall a. String -> (Json -> Maybe a) -> FO.Object Json -> Either JsonDecodeError a
    field label read object =
      maybe (Left (AtKey label MissingValue)) Right (FO.lookup label object >>= read)

type Order = { id :: Int, paid :: Boolean, items :: Array Item, shapes :: Array Shape, tags :: Array (Maybe String) }

decodeOrder :: Json -> Either JsonDecodeError Order
decodeOrder = decodeJson

decodeText :: String -> Either JsonDecodeError Order
decodeText = decodeJsonStringWith decodeOrder

main :: Effect Unit
main = do
  -- Every field, an optional one missing, a null tag and a shape of the program's own decoder.
  log $ show $ decodeText """{"id":1,"paid":true,"items":[{"sku":"a","quantity":2,"price":2.5,"note":"gift"},{"sku":"b","quantity":1,"price":10}],"shapes":[{"kind":"circle","size":1.5},{"size":2,"kind":"square"}],"tags":["x",null]}"""
  -- Unknown members are skipped, a repeated key takes its last value, and a null optional is Nothing.
  log $ show $ decodeText """ { "extra" : [1, {"a": null}], "id" : 7, "id" : 8, "paid" : false, "items" : [ { "sku" : "cé\n", "quantity" : -3, "price" : 1e2, "note" : null } ], "shapes" : [], "tags" : [] } """
  -- Text that does not decode gives argonaut's own errors.
  log $ show $ decodeText """{"id":1.5,"paid":true,"items":[],"shapes":[],"tags":[]}"""
  log $ show $ decodeText """{"id":1,"paid":true,"items":[{"sku":"a","price":1}],"shapes":[],"tags":[]}"""
  log $ show $ decodeText """{"id":1,"paid":true,"items":[],"shapes":[{"kind":"hexagon","size":1}],"tags":[]}"""
  log $ show $ decodeText """{"id":1,"paid":true,"items":[],"shapes":[],"tags":[3]}"""
  log $ show $ decodeText """{"id":1,"paid":true,"items":[],"shapes":[],"tags":[]} trailing"""
