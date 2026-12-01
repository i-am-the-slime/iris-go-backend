-- | The gopurs fork of argonaut-codecs' `decodeJsonStringWith`, whose foreign hands the text to
-- | `fallback` on JavaScript.
module Data.Argonaut.Decode.Parser where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode.Class (JsonDecodeError(..))
import Data.Argonaut.Parser (jsonParser)
import Data.Either (Either(..))

parseJson :: String -> Either JsonDecodeError Json
parseJson text = case jsonParser text of
  Left _ -> Left (TypeMismatch "JSON")
  Right json -> Right json

decodeJsonStringWith :: forall a. (Json -> Either JsonDecodeError a) -> String -> Either JsonDecodeError a
decodeJsonStringWith decoder = decodeJsonStringImpl 1 (\text -> parseJson text >>= decoder) decoder

foreign import decodeJsonStringImpl
  :: forall a
   . Int
  -> (String -> Either JsonDecodeError a)
  -> (Json -> Either JsonDecodeError a)
  -> String
  -> Either JsonDecodeError a
