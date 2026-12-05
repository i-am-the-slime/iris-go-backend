module Main where

import Prelude

import Control.Monad.Error.Class as MonadError
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Aff (Aff, launchAff_, throwError)
import Effect.Aff as Aff
import Effect.Class (liftEffect)
import Effect.Exception (Error, error, message, throw, try)
import Effect.Ref as Ref

halve :: Int -> Effect Int
halve n
  | n `mod` 2 == 1 = throw ("odd: " <> show n)
  | otherwise = pure (n / 2)

halveLater :: Int -> Aff Int
halveLater n
  | n `mod` 2 == 1 = throwError (error ("odd later: " <> show n))
  | otherwise = pure (n / 2)

describe :: Either Error Int -> String
describe = case _ of
  Left e -> "threw " <> message e
  Right n -> "got " <> show n

main :: Effect String
main = do
  seen <- Ref.new ""
  let note line = Ref.modify_ (_ <> line <> ";") seen
  halved <- try (halve 8)
  note (describe halved)
  odd <- MonadError.try (halve 3)
  note (describe odd)
  launchAff_ do
    later <- Aff.attempt (halveLater 6)
    liftEffect (note (describe later))
    oddLater <- MonadError.try (halveLater 5)
    liftEffect (note (describe oddLater))
  Ref.read seen
