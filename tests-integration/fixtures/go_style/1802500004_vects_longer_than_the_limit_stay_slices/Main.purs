module Main where

import Prelude

import Data.FastVect.FastVect (Vect, index, modify, replicate, toArray)
import Data.Foldable (sum)
import Effect (Effect)
import Effect.Console (log)
import Type.Proxy (Proxy(..))

ones :: Vect 100 Int
ones = replicate (Proxy @100) 1

main :: Effect Unit
main = do
  log "-- a vector of a hundred slots works as one of a few"
  let changed = modify (Proxy @99) (_ + 41) ones
  log (show [ index (Proxy @0) changed, index (Proxy @99) changed, sum changed, sum ones ])
  log (show (sum (toArray (map (_ * 2) changed))))
