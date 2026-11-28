module Main where

import Prelude

import Data.Array as Array
import Data.String (toLower, toUpper)
import Data.String.CodeUnits (fromCharArray, toCharArray)

lowerLetters :: String -> String
lowerLetters = toLower >>> toCharArray >>> Array.filter (\character -> character >= 'a' && character <= 'z') >>> fromCharArray

upperLetters :: String -> String
upperLetters = toUpper >>> toCharArray >>> Array.filter (\character -> character >= 'A' && character <= 'Z') >>> fromCharArray

withoutSpaces :: String -> String
withoutSpaces text = fromCharArray (Array.filter (_ /= ' ') (toCharArray text))

main :: Array String
main = [ lowerLetters "Hello, World!", upperLetters "straße", withoutSpaces "a b ü" ]
