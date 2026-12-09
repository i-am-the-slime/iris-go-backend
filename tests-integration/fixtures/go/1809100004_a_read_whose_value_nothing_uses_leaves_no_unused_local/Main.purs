module Main where

import Prelude

import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Semigroup.Foldable (intercalateMap)
import Effect (Effect)
import Effect.Aff (Aff, error, launchAff_, throwError)
import Foreign (Foreign)
import Type.Proxy (Proxy(..))
import Yoga.JSON (class ReadForeign, class WriteForeign, read, readJSON, write, writeJSON)
import Yoga.JSON.Error (renderHumanError, toJSONPath)
import Yoga.JSON.Generics (defaultOptions, genericReadForeignTaggedSum, genericWriteForeignTaggedSum)

data IntOrString = AnInt Int | AString String

derive instance Generic IntOrString _

instance ReadForeign IntOrString where
  readImpl = genericReadForeignTaggedSum defaultOptions

instance WriteForeign IntOrString where
  writeImpl = genericWriteForeignTaggedSum defaultOptions

-- | yoga-json's own test helper: a value written reads back, whatever it reads back as.
roundtrips :: forall a. ReadForeign a => WriteForeign a => a -> Aff Unit
roundtrips x = do
  x # write # shouldRead (Proxy :: _ a)
  x # writeJSON # shouldReadJSON (Proxy :: _ a)

shouldRead :: forall a. ReadForeign a => Proxy a -> Foreign -> Aff Unit
shouldRead _ = read >>> case _ of
  Left _ -> throwError (error "does not read")
  Right (_ :: a) -> pure unit

-- | The `Right` value goes unread: once the `Either` is returned apart as a failure, the
-- | local the decoded constructor was built in has no reference left.
shouldReadJSON :: forall a. ReadForeign a => Proxy a -> String -> Aff Unit
shouldReadJSON _ = readJSON >>> case _ of
  Left e -> throwError (error (intercalateMap "\n" renderHumanError e <> "\n" <> intercalateMap "\n" toJSONPath e))
  Right (_ :: a) -> pure unit

main :: Effect Unit
main = launchAff_ do
  roundtrips (AnInt 1)
  roundtrips (AString "x")
