module Main where

import Prelude

import Data.Enum (fromEnum)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)

isWordChar :: Char -> Boolean
isWordChar c = c == '_' || (fromEnum c >= 97 && fromEnum c <= 122) || fromEnum c >= 0xC0

scanWords :: String -> Int -> Int
scanWords text total = case CodeUnits.uncons text of
  Nothing -> total
  Just { head, tail } -> do
    let run = CodeUnits.countPrefix isWordChar tail
    scanWords (CodeUnits.drop run tail) (total * 3 + run * 10 + fromEnum head)

main :: Effect Unit
main = do
  log (show (map (\text -> scanWords text 0) [ "", "x", "xabc_def ghi", "xab😀cd", "xéèà! zz", "xa\xff", "x?abc" ]))
