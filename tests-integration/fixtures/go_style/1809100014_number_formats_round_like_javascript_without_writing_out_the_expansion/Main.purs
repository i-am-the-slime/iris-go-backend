module Main where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Number.Format (exponential, fixed, precision, toStringWith)
import Data.String as String
import Effect (Effect)
import Effect.Console (log)

-- Ties of the exact value round away from zero, carries move the point, and
-- values whose expansion is long or ends just after the kept digits.
values :: Array Number
values =
  [ 0.5, 1.5, 2.5, 0.125, 0.375, 1.005, 1.0e-7, 123.456, 9.995, 99.5, 999999.5, 0.05
  , 1.0e20, 4.35, 8.5, 0.000001, 1234567890123.5, 9.9999, 0.0005, 5.0e-324, 1.7976931348623157e308
  , 2.0e-5, 1.25, 1.35, 0.045, 1.0e15 + 0.5, 3.0, 0.1, 0.2, 0.3, 1.0 / 3.0, 2.0 / 3.0
  ]

formatted :: Number -> String
formatted n = String.joinWith " "
  ( map (\digits -> toStringWith (fixed digits) n) [ 0, 1, 2, 3, 6, 10, 20 ]
      <> map (\digits -> toStringWith (precision digits) n) [ 1, 2, 3, 6, 10, 17, 21 ]
      <> map (\digits -> toStringWith (exponential digits) n) [ 0, 1, 3, 10 ]
  )

main :: Effect Unit
main = do
  Array.foldMap (\n -> [ formatted n, formatted (negate n) ]) values # map log # Array.foldl (*>) (pure unit)
  log (show (Array.length (Array.filter (\i -> toStringWith (fixed 3) (Int.toNumber i * 1.1) /= toStringWith (fixed 3) (Int.toNumber i * 1.1 + 0.0)) (Array.range 1 1000))))
  log (String.joinWith "," (Array.range 1 40 <#> \i -> toStringWith (fixed 2) (Int.toNumber i * 0.005 + 1.0)))
