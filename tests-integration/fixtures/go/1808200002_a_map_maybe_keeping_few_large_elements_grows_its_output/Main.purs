module Main where

import Prelude

import Data.Array as A
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref as Ref

type Box = { x :: Number, y :: Number, width :: Number, height :: Number, label :: String, depth :: Int }

type Window = { startT :: Number, endT :: Number, box :: Box }

activeBoxes :: Number -> Array Window -> Array Box
activeBoxes t = A.mapMaybe \w -> if w.startT <= t && t < w.endT then Just w.box else Nothing

window :: Int -> Window
window index =
  { startT: toNumber index
  , endT: toNumber index + 2.0
  , box: { x: 1.0, y: 2.0, width: 3.0, height: 4.0, label: show index, depth: index }
  }
  where
  toNumber n = if n == 0 then 0.0 else 1.0 + toNumber (n - 1)

halves :: Array Int -> Array Int
halves xs = A.catMaybes (map (\x -> if x `mod` 2 == 0 then Just (x / 2) else Nothing) xs)

main :: Effect Unit
main = do
  count <- Ref.read =<< Ref.new 20
  let windows = A.range 0 count <#> window
  let active = activeBoxes 5.5 windows
  let everyActive = A.concatMap (\t -> activeBoxes t windows) [ 0.5, 1.5, 30.0 ]
  let halved = halves (A.range 1 count)
  let evens = A.mapMaybe (\x -> if x `mod` 2 == 0 then Just x else Nothing) (A.range 1 count)
  when (A.length active /= 2 || map _.depth active /= [ 4, 5 ] || A.length halved /= 10 || A.last halved /= Just 10 || A.length evens /= 10 || A.last evens /= Just 20 || A.length everyActive /= 3) do
    throw "the active boxes are wrong"
