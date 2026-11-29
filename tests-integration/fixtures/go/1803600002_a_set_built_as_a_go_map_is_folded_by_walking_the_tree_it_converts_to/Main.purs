module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (any, foldl, foldr, sum)
import Data.Set as Set

type Folded = { total :: Int, descending :: Array Int, large :: Boolean, shown :: String }

main :: Folded
main = do
  let seen = foldl (\set value -> Set.insert ((value * value) `mod` 97) set) Set.empty (Array.range 1 500)
  { total: sum seen
  , descending: foldl (\later value -> [ value ] <> later) [] seen
  , large: any (_ > 90) seen
  , shown: foldr (\value shown -> show value <> "," <> shown) "" seen
  }
