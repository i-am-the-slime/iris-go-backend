module Main where

import Prelude

import Control.Monad.Except (Except, except, runExcept, throwError)
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic, Argument(..), Constructor(..), Sum(..), to)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (message, throw, try)
import Effect.Unsafe (unsafePerformEffect)

data T = A Int | B Int

derive instance Generic T _

instance Show T where
  show = case _ of
    A n -> "(A " <> show n <> ")"
    B n -> "(B " <> show n <> ")"

-- Parsing catches an exception, as yoga-json's parseJSON does.
parse :: String -> Except String Int
parse text = except case unsafePerformEffect (try (number text)) of
  Left e -> Left (message e)
  Right n -> Right n
  where
  number t = case Int.fromString t of
    Just n -> pure n
    Nothing -> throw ("not a number: " <> t)

readRep :: Int -> Except String (Sum (Constructor "A" (Argument Int)) (Constructor "B" (Argument Int)))
readRep n
  | n < 0 = throwError ("negative: " <> show n)
  | n > 100 = readRep (n - 100)
  | n < 10 = pure (Inl (Constructor (Argument n)))
  | otherwise = pure (Inr (Constructor (Argument n)))

readT :: Int -> Except String T
readT n = map to (readRep n)

-- Only whether the text reads as a T matters: the T it reads is never looked at.
reads :: String -> Boolean
reads text = case runExcept ((readT <=< parse) text) of
  Left _ -> false
  Right (_ :: T) -> true

shouldRead :: String -> Effect Unit
shouldRead text = case runExcept ((readT <=< parse) text) of
  Left e -> throw e
  Right (_ :: T) -> pure unit

-- The T is read here.
shown :: String -> String
shown text = case runExcept ((readT <=< parse) text) of
  Left e -> "error: " <> e
  Right t -> show t

main :: Effect Unit
main = do
  shouldRead "1"
  shouldRead "112"
  log "read both"
  log (show (map reads [ "3", "42", "-1", "x", "205" ]))
  log (show (map shown [ "3", "42", "-1", "x", "205" ]))
