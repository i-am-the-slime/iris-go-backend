module Main where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.String.CodeUnits as CU
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let count = Array.length [ 1, 2, 3 ]
  let text = CU.fromCharArray (Array.replicate count 'x')
  let negative = maybe (-16) identity (Nothing :: Maybe Int)
  log (CU.dropRight negative text)
  log (show (count - negative))
  log (show (count - negative * count))
  log (show (Int.toNumber count - maybe (-2.5) identity (Nothing :: Maybe Number)))
  log (show (Array.range 1 count <#> \at -> at - (-1)))
