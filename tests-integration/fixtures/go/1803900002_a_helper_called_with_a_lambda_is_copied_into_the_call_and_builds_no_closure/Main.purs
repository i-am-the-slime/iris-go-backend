module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))

type Machine = { stack :: Array Int, total :: Int }

add :: Machine -> Machine
add machine = pop \value rest -> rest { total = rest.total + value }
  where
  pop continue = case Array.uncons machine.stack of
    Just { head, tail } -> continue head machine { stack = tail }
    Nothing -> machine

main :: Array String
main = [ show (add (add { stack: [ 1, 2, 3 ], total: 0 })).total ]
