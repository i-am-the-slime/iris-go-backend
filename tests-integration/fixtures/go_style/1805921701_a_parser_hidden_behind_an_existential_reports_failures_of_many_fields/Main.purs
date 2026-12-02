module Main where

import Prelude

import Control.Monad.Rec.Class (Step)
import Control.Monad.Rec.Class as Rec
import Data.Either (Either(..))
import Data.Exists (Exists, mkExists, runExists)
import Effect (Effect)
import Effect.Console (log)

data ReadError
  = Unknown { word :: String, option :: String, hint :: String, expected :: String }
  | Empty { option :: String, hint :: String }

instance Show ReadError where
  show (Unknown failure) = "unknown " <> failure.word <> " for " <> failure.option <> " (" <> failure.hint <> ", expected " <> failure.expected <> ")"
  show (Empty failure) = "empty " <> failure.option <> " (" <> failure.hint <> ")"

newtype Reader a = Reader { name :: String, read :: String -> Either ReadError a }

data Parser a
  = Option (Reader a)
  | Done a
  | Apply (Exists (Applied a))

data Applied a x = Applied (Parser (x -> a)) (Parser x)

instance Functor Parser where
  map f parser = Apply (mkExists (Applied (Done f) parser))

instance Apply Parser where
  apply function argument = Apply (mkExists (Applied function argument))

instance Applicative Parser where
  pure = Done

parse :: forall a. Parser a -> String -> Either ReadError a
parse parser word = case parser of
  Option (Reader reader) -> reader.read word
  Done a -> Right a
  Apply applied -> runExists (\(Applied function argument) -> parse function word <*> parse argument word) applied

data Command = Hello | Bye

instance Show Command where
  show Hello = "hello"
  show Bye = "bye"

command :: Parser Command
command = Option (Reader { name: "command", read: readCommand })
  where
  readCommand "hello" = Right Hello
  readCommand "bye" = Right Bye
  readCommand "" = Left (Empty { option: "command", hint: "say hello or bye" })
  readCommand word = Left (Unknown { word, option: "command", hint: "a greeting", expected: "hello or bye" })

modifier :: Parser (Command -> Command)
modifier = Option (Reader { name: "modifier", read: readModifier })
  where
  readModifier "" = Left (Empty { option: "modifier", hint: "anything" })
  readModifier _ = Right identity

stepped :: Either ReadError (Step Command Unit) -> String
stepped = case _ of
  Left failure -> "failed: " <> show failure
  Right (Rec.Loop next) -> "loop with " <> show next
  Right (Rec.Done _) -> "done"

main :: Effect Unit
main = do
  let stepping = Rec.Loop <$> command :: Parser (Step Command Unit)
  let parser = ((>>>) <$> modifier <*> modifier) <*> command
  log (show (parse parser "bye"))
  log (show (parse parser "hello"))
  log (show (parse parser "wave"))
  log (show (parse parser ""))
  log (stepped (parse stepping "bye"))
  log (stepped (parse stepping "wave"))
  log (stepped (parse (pure (Rec.Done unit)) "anything"))
