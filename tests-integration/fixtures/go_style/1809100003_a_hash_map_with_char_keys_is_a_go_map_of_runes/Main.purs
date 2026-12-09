module Main where

import Prelude

import Data.Foldable (foldl)
import Data.HashMap as HM
import Data.HashSet as HS
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (logShow)

-- | Counts the characters of a text in a HashMap keyed by Char.
counts :: Array Char -> HM.HashMap Char Int
counts = foldl (\seen letter -> HM.insertWith (+) letter 1 seen) HM.empty

main :: Effect Unit
main = do
  let letters = HM.fromArray [ Tuple 'b' 2, Tuple 'a' 1, Tuple 'z' 26, Tuple '日' 3 ]
  logShow (HM.lookup 'a' letters)
  logShow (HM.lookup 'q' letters)
  logShow (HM.toArrayBy Tuple (HM.upsert (_ + 1) 'b' 0 letters))
  logShow (HM.singleton 'x' 10 # HM.upsert (_ + 1) 'x' 1)
  logShow (HM.toArrayBy Tuple (HM.delete 'z' letters))
  logShow (HM.toArrayBy Tuple (counts [ 'm', 'i', 's', 's', 'i', 's', 's', 'i', 'p', 'p', 'i' ]))
  logShow (HS.toArray (HS.fromArray [ 'q', 'a', 'q', 'Z' ]))
