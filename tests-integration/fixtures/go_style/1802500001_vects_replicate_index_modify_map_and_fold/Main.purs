module Main where

import Prelude

import Data.FastVect.FastVect (Vect, fromArray, index, indexModulo, modify, replicate, set, toArray)
import Data.Foldable (foldl, length, sum)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import Type.Proxy (Proxy(..))

zeroes :: Vect 4 Int
zeroes = replicate (Proxy @4) 0

counted :: Vect 4 Int
counted = mapWithIndex (\position value -> position * 10 + value) zeroes

main :: Effect Unit
main = do
  log "-- replicate fills every slot"
  log (show (toArray zeroes))
  log "-- index reads a slot by a type-level position or an Int"
  log (show [ index (Proxy @2) counted, indexModulo 3 counted, indexModulo 5 counted ])
  log "-- modify and set change one slot"
  log (show (toArray (modify (Proxy @1) (_ + 7) counted)))
  log (show (toArray (set (Proxy @3) 99 counted)))
  log "-- map and fold go over every slot"
  log (show (toArray (map (_ * 2) counted)))
  log (show [ foldl (\total value -> total * 2 + value) 0 counted, sum counted, length counted ])
  log "-- fromArray takes an array of the right length only"
  log (show (toArray <$> (fromArray (Proxy @4) [ 5, 6, 7, 8 ] :: Maybe (Vect 4 Int))))
  log (show (toArray <$> (fromArray (Proxy @4) [ 5, 6 ] :: Maybe (Vect 4 Int))))
