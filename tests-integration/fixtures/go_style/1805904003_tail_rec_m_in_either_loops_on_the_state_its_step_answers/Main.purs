module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

type Machine = { i :: Int, a :: Int, b :: Int }

run :: Int -> Int -> Either String Int
run limit n = tailRecM go { i: 0, a: 1, b: 2 }
  where
  go :: Machine -> Either String (Step Machine Int)
  go st
    | st.i >= n = Right (Done (st.a * 7 + st.b))
    | st.a > limit = Left ("over at " <> show st.i)
    | otherwise = Right (Loop { i: st.i + 1, a: st.a + st.b, b: st.a })

collatz :: Int -> Either Int (Array Int)
collatz start = tailRecM step { n: start, seen: [] }
  where
  step { n, seen }
    | n == 1 = Right (Done seen)
    | n < 0 = Left n
    | n `mod` 2 == 0 = Right (Loop { n: n / 2, seen: seen <> [ n ] })
    | otherwise = Right (Loop { n: 3 * n + 1, seen })

firstOver :: Int -> Maybe Int
firstOver bound = tailRecM (\x -> if x > bound then Just (Done x) else if x == 0 then Nothing else Just (Loop (x * 2))) 1

main :: Effect Unit
main = do
  log (show (run 1000000 10))
  log (show (run 1000 30))
  log (show (run 10 0))
  log (show (collatz 27))
  log (show (collatz 1))
  log (show (firstOver 1000))
