-- | argonaut-codecs' decoding classes as the library declares them, so that the decoders the
-- | compiler reads text into are the library's own instances.
module Data.Argonaut.Decode.Class where

import Prelude

import Data.Argonaut.Core (Json, isNull, toArray, toBoolean, toNumber, toObject, toString)
import Data.Traversable (traverse)
import Data.Either (Either(..))
import Data.Int (fromNumber)
import Data.Maybe (Maybe(..), maybe)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.TraversableWithIndex (traverseWithIndex)
import Foreign.Object as FO
import Prim.Row as Row
import Prim.RowList as RL
import Record as Record
import Type.Proxy (Proxy(..))

data JsonDecodeError
  = TypeMismatch String
  | AtIndex Int JsonDecodeError
  | AtKey String JsonDecodeError
  | MissingValue

instance showJsonDecodeError :: Show JsonDecodeError where
  show = case _ of
    TypeMismatch kind -> "(TypeMismatch " <> show kind <> ")"
    AtIndex index error -> "(AtIndex " <> show index <> " " <> show error <> ")"
    AtKey key error -> "(AtKey " <> show key <> " " <> show error <> ")"
    MissingValue -> "MissingValue"

class DecodeJson a where
  decodeJson :: Json -> Either JsonDecodeError a

instance decodeJsonInt :: DecodeJson Int where
  decodeJson json = maybe (Left (TypeMismatch "Integer")) Right (toNumber json >>= fromNumber)

instance decodeJsonNumber :: DecodeJson Number where
  decodeJson json = maybe (Left (TypeMismatch "Number")) Right (toNumber json)

instance decodeJsonString :: DecodeJson String where
  decodeJson json = maybe (Left (TypeMismatch "String")) Right (toString json)

instance decodeJsonBoolean :: DecodeJson Boolean where
  decodeJson json = maybe (Left (TypeMismatch "Boolean")) Right (toBoolean json)

instance decodeJsonMaybe :: DecodeJson a => DecodeJson (Maybe a) where
  decodeJson json
    | isNull json = Right Nothing
    | otherwise = Just <$> decodeJson json

instance decodeArray :: DecodeJson a => DecodeJson (Array a) where
  decodeJson json = case toArray json of
    Nothing -> Left (TypeMismatch "Array")
    Just items -> traverseWithIndex (\index item -> lmapError (AtIndex index) (decodeJson item)) items

instance decodeRecord :: (GDecodeJson row list, RL.RowToList row list) => DecodeJson (Record row) where
  decodeJson json = case toObject json of
    Just object -> gDecodeJson object (Proxy :: Proxy list)
    Nothing -> Left (TypeMismatch "Object")

class GDecodeJson (row :: Row Type) (list :: RL.RowList Type) | list -> row where
  gDecodeJson :: forall proxy. FO.Object Json -> proxy list -> Either JsonDecodeError (Record row)

instance gDecodeJsonNil :: GDecodeJson () RL.Nil where
  gDecodeJson _ _ = Right {}

instance gDecodeJsonCons ::
  ( DecodeJsonField value
  , GDecodeJson rowTail tail
  , IsSymbol field
  , Row.Cons field value rowTail row
  , Row.Lacks field rowTail
  ) =>
  GDecodeJson row (RL.Cons field value tail) where
  gDecodeJson object _ = do
    let label = reflectSymbol (Proxy :: Proxy field)
    case decodeJsonField (FO.lookup label object) of
      Nothing -> Left (AtKey label MissingValue)
      Just (Left error) -> Left (AtKey label error)
      Just (Right value) -> do
        rest <- gDecodeJson object (Proxy :: Proxy tail)
        Right (Record.insert (Proxy :: Proxy field) value rest)

class DecodeJsonField a where
  decodeJsonField :: Maybe Json -> Maybe (Either JsonDecodeError a)

instance decodeFieldMaybe :: DecodeJson a => DecodeJsonField (Maybe a) where
  decodeJsonField = case _ of
    Nothing -> Just (Right Nothing)
    Just json -> Just (decodeJson json)

else instance decodeFieldId :: DecodeJson a => DecodeJsonField a where
  decodeJsonField json = decodeJson <$> json

lmapError :: forall a. (JsonDecodeError -> JsonDecodeError) -> Either JsonDecodeError a -> Either JsonDecodeError a
lmapError wrap = case _ of
  Left error -> Left (wrap error)
  Right value -> Right value

instance decodeJsonJson :: DecodeJson Json where
  decodeJson = Right

instance decodeForeignObject :: DecodeJson a => DecodeJson (FO.Object a) where
  decodeJson json = case toObject json of
    Nothing -> Left (TypeMismatch "Object")
    Just object -> traverse decodeJson object

getField :: forall a. DecodeJson a => FO.Object Json -> String -> Either JsonDecodeError a
getField object key = case FO.lookup key object of
  Nothing -> Left (AtKey key MissingValue)
  Just json -> lmapError (AtKey key) (decodeJson json)

infix 7 getField as .:

getFieldOptional' :: forall a. DecodeJson a => FO.Object Json -> String -> Either JsonDecodeError (Maybe a)
getFieldOptional' object key = case FO.lookup key object of
  Nothing -> Right Nothing
  Just json
    | isNull json -> Right Nothing
    | otherwise -> lmapError (AtKey key) (Just <$> decodeJson json)

infix 7 getFieldOptional' as .:?
