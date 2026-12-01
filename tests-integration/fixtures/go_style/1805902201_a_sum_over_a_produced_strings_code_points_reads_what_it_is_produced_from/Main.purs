module Main where

import Prelude

import Data.Array as Array
import Data.Enum (fromEnum)
import Data.String.CodePoints as CodePoints
import Data.String.CodeUnits as CodeUnits
import Data.String.Common as String
import Effect (Effect)
import Effect.Console (log)

checksum :: String -> Int
checksum = Array.foldl (\total point -> total + fromEnum point) 0 <<< CodePoints.toCodePointArray

loneSurrogate :: String
loneSurrogate = CodeUnits.fromCharArray (Array.take 1 (CodeUnits.toCharArray "😀"))

texts :: Array String
texts = [ "", "HelloWorld_PureScript2026 ", "line\"a\\b\tc\n123456789\x7f\x01" <> "9", "MiXeD ÀÉ ß", "ΣΑΣ", loneSurrogate <> "x" ]

main :: Effect Unit
main = do
  log (show (map (checksum <<< String.toLower) texts))
  log (show (map (checksum <<< String.toUpper) texts))
  log (show (map (checksum <<< show) texts))
  log (show (map (checksum <<< CodePoints.fromCodePointArray <<< CodePoints.toCodePointArray) texts))
  log (show (map (\n -> checksum (CodePoints.take n (String.joinWith "" (Array.replicate 7 "a😀é")))) [ -1, 0, 1, 2, 3, 10, 20, 21, 30 ]))
  log (show (map (\text -> checksum (CodePoints.take 3 text)) texts))
