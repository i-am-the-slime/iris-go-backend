module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String.Regex as Regex
import Data.String.Regex.Flags (RegexFlags, global, ignoreCase, noFlags, sticky, unicode)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

-- Without the u flag the i flag compares what toUpperCase makes of each
-- character, and never makes ASCII of a character beyond it: the long s, the
-- Kelvin sign, ẞ, the ohm and the angstrom sign keep to themselves. With u it
-- folds them, and the long s and the Kelvin sign become word characters for
-- word boundaries.
main :: Effect Unit
main = do
  for_ patterns \(source /\ flags) ->
    for_ texts \text -> log (described source flags text)
  where
  patterns =
    [ "s" /\ ignoreCase
    , "k" /\ ignoreCase
    , "ß" /\ ignoreCase
    , "Ω" /\ ignoreCase
    , "å" /\ ignoreCase
    , "[a-z]+" /\ ignoreCase
    , "[^k]" /\ ignoreCase
    , "\\w+" /\ ignoreCase
    , "\\W" /\ ignoreCase
    , "\\u017f" /\ ignoreCase
    , "s" /\ (ignoreCase <> unicode)
    , "k" /\ (ignoreCase <> unicode)
    , "[^k]" /\ (ignoreCase <> unicode)
    , "\\w+" /\ (ignoreCase <> unicode)
    , "a\\b" /\ (ignoreCase <> unicode)
    , "\\B\\W" /\ (ignoreCase <> unicode)
    , "\\b\\w+\\b" /\ (ignoreCase <> unicode)
    , "\\b" /\ (ignoreCase <> unicode <> sticky)
    , "a\\b" /\ ignoreCase
    , "a\\b" /\ unicode
    ]
  texts =
    [ "s S ſ k K K"
    , "ß ẞ SS Ω ω Ω Å å Å µ μ Μ ǅ ǆ"
    , "aſ aK as"
    , Array.fold (Array.replicate 200 "Straße ſtraſſe KELVIN Kelvin ")
    ]

described :: String -> RegexFlags -> String -> String
described source flags text = source <> " " <> show flags <> " " <> show (Array.length matches) <> " " <> show (Array.take 12 matches)
  <> " | "
  <> show (Regex.search pattern text)
  <> " | "
  <> show (Regex.test pattern text)
  where
  pattern = unsafeRegex source flags
  matches = case Regex.match (unsafeRegex source (flags <> global)) text of
    Nothing -> []
    Just found -> Array.fromFoldable found
