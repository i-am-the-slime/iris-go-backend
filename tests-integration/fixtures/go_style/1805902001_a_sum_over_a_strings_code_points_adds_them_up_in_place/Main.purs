module Main where

import Prelude

import Data.Array as Array
import Data.Enum (fromEnum)
import Data.String.CodePoints as CodePoints
import Data.String.CodeUnits as CodeUnits
import Data.String.Common as String
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Console (log)

checksum :: String -> Int
checksum = Array.foldl (\total point -> total + fromEnum point) 0 <<< CodePoints.toCodePointArray

seeded :: String -> Int
seeded text = Array.foldl (\total point -> total + fromEnum point) 1000 (CodePoints.toCodePointArray text)

loneSurrogate :: String
loneSurrogate = CodeUnits.fromCharArray (Array.take 1 (CodeUnits.toCharArray "😀"))

main :: Effect Unit
main = do
  log (show (checksum ""))
  log (show (checksum "HelloWorld_PureScript2026 HelloWorld_PureScript2026 "))
  log (show (checksum (String.joinWith "" (Array.replicate 9 "a😀é")) + checksum "z"))
  log (show (checksum ("before" <> loneSurrogate <> "after")))
  log (show (seeded (String.toLower "MiXeD CaSe ÀÉ")))
  let fields = String.split (Pattern ",") "abc,déf,,😀"
  log (show (Array.foldl (\total field -> total + checksum field) (Array.length fields) fields))
