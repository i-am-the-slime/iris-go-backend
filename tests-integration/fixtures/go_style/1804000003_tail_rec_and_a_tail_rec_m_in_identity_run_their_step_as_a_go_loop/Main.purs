module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec, tailRecM)
import Data.Identity (Identity(..))
import Data.Newtype (un)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- tailRec with several Loop sites and a Done that carries a record"
  log (showDigits (digitsOf 9071503))
  log (showDigits (digitsOf 0))
  log "-- tailRecM in Identity"
  log (show (un Identity (gcdOf 1071 462)))
  log (show (un Identity (gcdOf 17 5)))
  log "-- ten million steps run in constant stack"
  log (show (tailRec (\state -> if state.index >= 10000000 then Done state.total else Loop { index: state.index + 1, total: (state.total + state.index) `mod` 1000003 }) { index: 0, total: 0 }))
  log (show (un Identity (tailRecM (\index -> pure if index >= 10000000 then Done index else Loop (index + 1)) 0)))

type Digits = { count :: Int, sum :: Int, odd :: Int }

showDigits :: Digits -> String
showDigits digits = show digits.count <> " digits, sum " <> show digits.sum <> ", " <> show digits.odd <> " odd"

digitsOf :: Int -> Digits
digitsOf = tailRec go <<< { rest: _, count: 0, sum: 0, odd: 0 }
  where
  go state
    | state.rest == 0 && state.count == 0 = Done { count: 1, sum: 0, odd: 0 }
    | state.rest == 0 = Done { count: state.count, sum: state.sum, odd: state.odd }
    | state.rest `mod` 2 == 1 = Loop state { rest = state.rest / 10, count = state.count + 1, sum = state.sum + state.rest `mod` 10, odd = state.odd + 1 }
    | otherwise = Loop state { rest = state.rest / 10, count = state.count + 1, sum = state.sum + state.rest `mod` 10 }

gcdOf :: Int -> Int -> Identity Int
gcdOf a b = tailRecM step { a, b }
  where
  step pair
    | pair.b == 0 = pure (Done pair.a)
    | otherwise = pure (Loop { a: pair.b, b: pair.a `mod` pair.b })
