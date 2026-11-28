module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Number (nan)
import Effect (Effect)
import Effect.Console (log)

summary :: Array Int -> String
summary numbers = show (Array.length numbers) <> " " <> show (sum numbers)

main :: Effect Unit
main = do
  log (show (Array.union [ 1, 2, 2, 3 ] [ 3, 4, 4, 1, 5 ]))
  log (show (Array.union [] [ 2, 2, 1 ]))
  log (show (Array.union [ 1, 1 ] []))
  log (show (Array.union [ "a", "b" ] [ "b", "c", "c" ]))
  log (show (Array.union [ 'x' ] [ 'y', 'x', 'y' ]))
  log (show (Array.union [ false ] [ true, false, true ]))
  log (show (Array.union [ nan, 1.0 ] [ nan, 1.0, nan, 2.0 ]))
  log (summary (Array.union (Array.range 1 40) (Array.range 30 50 <> Array.range 45 60)))
  log (summary (Array.union [ 1 ] (Array.range 1 100 <> Array.range 50 150)))
  log (show (Array.union [ 0 ] (Array.range 0 3 >>= \number -> [ number, number ])))
