module Main where

import Prelude

import Data.Char (toCharCode)
import Data.Foldable (foldl, for_)
import Data.String.CodeUnits (toCharArray)
import Effect (Effect)
import Effect.Console (log)

checksum :: String -> Int
checksum text = foldl (\total char -> (total * 31 + toCharCode char `mod` 1000003) `mod` 1000003) 0 (toCharArray text)

lastDigits :: String -> Int
lastDigits text = foldl (\total char -> total + toCharCode char `mod` 100) 0 (toCharArray text)

main :: Effect Unit
main = for_ [ "", "abc", "héllo", "日本語", "a😀b", "\xFFFF\x0000" ] \text ->
  log (show (checksum text) <> " " <> show (lastDigits text))
