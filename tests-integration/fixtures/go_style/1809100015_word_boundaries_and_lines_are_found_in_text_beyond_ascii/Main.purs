module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String.Regex as Regex
import Data.String.Regex.Flags (RegexFlags, global, ignoreCase, multiline, noFlags, unicode)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

-- Word boundaries, lines and words beside é, 😀 and the other characters
-- beyond ASCII that PureScript sources hold, in short texts and in one long
-- enough that a search runs past many of them.
main :: Effect Unit
main = do
  for_ patterns \(source /\ flags) ->
    for_ texts \text -> log (described source flags text)
  where
  patterns =
    [ "\\b[a-z][A-Za-z0-9_']*\\b" /\ global
    , "\\b[a-z][A-Za-z0-9_']*\\b" /\ (global <> unicode)
    , "\\bé\\w*" /\ global
    , "\\w+é\\b" /\ global
    , "\\B\\w+" /\ global
    , "\\b(?:let|in|where|forall)\\b" /\ (global <> ignoreCase)
    , "(\\w+)\\s*::\\s*(\\w+)\\b" /\ global
    , "^\\S+$" /\ (global <> multiline)
    , "(\\w)$" /\ (global <> multiline)
    , "\\b" /\ global
    , "é\\B|😀\\b|\\b→" /\ (global <> unicode)
    , "[^\\x00-\\x7f]+\\b" /\ global
    , "\\b\\w+\\b" /\ noFlags
    ]
  texts =
    [ ""
    , "é"
    , "aé café éa"
    , "foo :: Int -- ∀ a → b\nbar :: Maybe a → a\n  😀 where\nIn LET forall"
    , "naïve über 😀x x😀 straße_1 Ünïcödé\n→arrow← ∀x. x"
    , Array.fold (Array.replicate 300 "let ä = über_1 → b 😀 in\nmap fooé ∀ x :: Int\n")
    ]

described :: String -> RegexFlags -> String -> String
described source flags text = source <> " " <> show flags <> " " <> show (Array.length matches) <> " " <> show (Array.take 8 matches)
  <> " | "
  <> show (Regex.search pattern text)
  <> " | "
  <> show (Array.length (Regex.split pattern text))
  <> " | "
  <> show (Regex.replace pattern "<$&>" (Array.fold (Array.take 2 (Regex.split newline text))))
  where
  pattern = unsafeRegex source flags
  newline = unsafeRegex "\\n" noFlags
  matches = case Regex.match pattern text of
    Nothing -> []
    Just found -> Array.fromFoldable found
