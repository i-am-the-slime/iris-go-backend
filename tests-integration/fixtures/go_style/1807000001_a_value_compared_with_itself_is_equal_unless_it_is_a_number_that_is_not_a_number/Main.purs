module Main where

import Prelude

import Data.Array ((..))
import Data.Int (toNumber)
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Effect.Console (logShow)

equalToItself :: forall a. Eq a => a -> Boolean
equalToItself value = value == value

-- | The share of a text each of its first prefixes holds: the empty prefix of the empty text
-- | holds 0 / 0, which is not a number.
shares :: String -> Int -> Array Number
shares text count = 0 .. count <#> \taken ->
  toNumber (SCU.length (SCU.take taken text)) / toNumber (SCU.length text)

prefixes :: String -> Int -> Array String
prefixes text count = 0 .. count <#> \taken -> SCU.take taken text

main :: Effect Unit
main = do
  logShow (map equalToItself (shares "😀é" 3))
  logShow (map equalToItself (shares "" 1))
  logShow (map (\prefix -> SCU.length prefix == SCU.length prefix) (prefixes "😀é" 3))
  logShow (map (\share -> share <= share) (shares "" 1))
