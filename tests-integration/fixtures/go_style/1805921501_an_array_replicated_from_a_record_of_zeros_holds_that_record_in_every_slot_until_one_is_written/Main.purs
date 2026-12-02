module Main where

import Prelude

import Control.Monad.ST.Class (liftST)
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Int (toNumber)
import Effect (Effect, forE)
import Effect.Console (log)
import Partial.Unsafe (unsafePartial)

type Slot = { name :: String, count :: Int, seen :: Boolean, weight :: Number }

emptySlot :: Slot
emptySlot = { name: "", count: 0, seen: false, weight: 0.0 }

main :: Effect Unit
main = do
  let size = Array.length (Array.range 1 5)
  slots <- STArray.unsafeThaw (Array.replicate size { name: "", count: 0, seen: false, weight: 0.0 }) # liftST
  forE 0 size \index ->
    when (index `mod` 2 == 0) do
      let slot = { name: "slot " <> show index, count: index * index, seen: true, weight: toNumber index / 2.0 }
      unsafePartial (STArrayPartial.poke index slot slots) # liftST
  filled <- STArray.unsafeFreeze slots # liftST
  log (show filled)
  log (show (Array.replicate (size - 2) { name: "x", count: 0, seen: false, weight: 0.0 }))
  log (show (Array.replicate (size - 3) { inner: { count: 0, name: "" }, flag: false }))
  log (show (Array.replicate (size - 3) emptySlot))
  log (show (Array.length (Array.replicate (2 - size) { count: 0 })))
