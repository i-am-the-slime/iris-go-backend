module Main where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (all, any, foldl)
import Data.String.CodeUnits (toCharArray)
import Effect (Effect)
import Effect.Console (log, logShow)

isNumber :: String -> Boolean
isNumber text = text /= "" && all (\char -> char >= '0' && char <= '9') (toCharArray text)

checksum :: String -> Int
checksum text = foldl (\total char -> (total * 31 + toCharCode char) `mod` 1000003) 7 (toCharArray text)

main :: Effect Unit
main = do
  logShow (map isNumber [ "", "123", "12a", "٣", "1𝒜" ])
  logShow (map checksum [ "", "abc", "é", "a𝒜b", "z�z" ])
  logShow (any (_ == 'é') (toCharArray "café"))
  logShow (Array.length (Array.filter (_ > 'a') (toCharArray "b𝒜a")))
  log "done"
