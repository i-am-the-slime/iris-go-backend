module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)
import Data.String as String
import Data.UInt (UInt, fromInt, fromInt', fromNumber, fromNumber', fromString, shl, shr, toInt, toInt', toNumber, zshr, (.&.), (.^.), (.|.))
import Data.UInt as UInt
import Effect (Effect)
import Effect.Console (log)

-- UInts wrap modulo 2^32 as JavaScript's `>>> 0` does: arithmetic, the bitwise operators of 32-bit
-- integers, and the conversions from Int, Number and String.
main :: Effect Unit
main = do
  log $ line (map (show <<< fromInt) [ 0, 1, -1, 2147483647, -2147483648, 123456789 ])
  log $ line (map (show <<< fromNumber) [ 0.0, 1.9, -1.9, 4294967295.0, 4294967296.0, 1.0e10, -0.5, 1.0e300 ])
  log $ line (map (show <<< fromNumber') [ 3.0, 3.5, -1.0, 4294967296.0 ])
  log $ line (map (show <<< fromInt') [ 5, -5 ])
  log $ line (map (\u -> show (toInt u) <> "/" <> show (toInt' u) <> "/" <> show (toNumber u)) [ fromInt 7, top, fromNumber 2147483648.0 ])
  log $ line (pairs <#> \(a /\ b) -> String.joinWith " " [ show (a + b), show (a - b), show (a * b), show (a / b), show (a `mod` b) ])
  log $ line (pairs <#> \(a /\ b) -> String.joinWith " " [ show (a .&. b), show (a .|. b), show (a .^. b), show (shl a b), show (shr a b), show (zshr a b), show (UInt.complement a) ])
  log $ line (pairs <#> \(a /\ b) -> show (compare a b) <> show (a == b))
  log $ line (map (show <<< fromString) [ "", "0", "12", " 12 ", "12.0", "12.5", "1e3", "5e0", "0x1F", "-0x10", "-1", "+7", "00012", "4294967295", "4294967296", "Infinity", "12abc", "0b11", "\t\n 9" ])
  log $ line (map (show <<< UInt.pow (fromInt 3)) [ fromInt 0, fromInt 5, fromInt 20, fromInt 31 ])
  log $ line (map show [ UInt.floor 2.7, UInt.ceil 2.1, UInt.round 2.5, UInt.floor (-3.0), UInt.ceil 1.0e12 ])
  log $ show (bottom :: UInt) <> " " <> show (top :: UInt) <> " " <> show (UInt.even (fromInt 4)) <> show (UInt.odd (fromInt 4))
  where
  line :: Array String -> String
  line = String.joinWith ", "
  values = [ fromInt 0, fromInt 1, fromInt 7, fromInt 31, fromInt 32, fromNumber 2147483648.0, top ]
  pairs = do
    a <- values
    b <- values
    pure (a /\ b)

infixr 6 Tuple as /\

data Tuple a b = Tuple a b
