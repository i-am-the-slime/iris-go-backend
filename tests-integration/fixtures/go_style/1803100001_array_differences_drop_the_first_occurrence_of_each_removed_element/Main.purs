module Main where

import Prelude

import Data.Array ((\\))
import Data.Array as Array
import Data.Number (nan)
import Effect (Effect)
import Effect.Console (log)

digitsLeft :: Array Int -> Array Int
digitsLeft taken = Array.difference (Array.range 1 9) (taken <#> \digit -> digit `mod` 10)

longRun :: Int -> Array Int
longRun size = Array.range 1 size <#> \number -> number `mod` 7

main :: Effect Unit
main = do
  log (show (Array.difference [ 1, 2, 2, 3, 2, 4 ] [ 2, 4, 2, 9 ]))
  log (show (Array.difference [ 3, 1, 3, 1 ] [ 1, 1, 1, 3 ]))
  log (show (Array.difference ([] :: Array Int) [ 1, 2 ]))
  log (show (Array.difference [ 5, 4, 5 ] []))
  log (show (digitsLeft [ 13, 5, 25, 7, 40 ]))
  log (show ([ 'a', 'b', 'a', 'c' ] \\ [ 'a', 'c', 'c' ]))
  log (show ([ "one", "two", "one" ] \\ [ "one" ]))
  log (show ([ true, false, true ] \\ [ true, true, true ]))
  log (show ([ 1.5, nan, 0.0, nan, 2.5 ] \\ [ nan, -0.0, 1.5 ]))
  log (show (Array.difference (longRun 50) (longRun 20)))
  log (show (Array.length (Array.difference (longRun 50) (longRun 20 <> [ 3, 3, 3, 3, 3, 3, 3, 3 ]))))
  log (show (Array.difference (longRun 40) (Array.range 0 6 >>= \number -> [ number, number ])))
  log (show (Array.difference [ 0, 1, 2, 3, 1 ] (Array.range 0 1 >>= \number -> [ number, number ])))
  log (show (Array.difference (Array.range 1 40) (Array.range 35 5 <> [ 2, 2, 41 ])))
