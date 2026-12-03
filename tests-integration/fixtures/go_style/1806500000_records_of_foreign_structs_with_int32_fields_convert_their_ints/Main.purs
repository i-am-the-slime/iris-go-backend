module Main where

import Prelude

import Data.Array (length, range)
import Data.Foldable (sum)
import Data.Int (floor, round, toNumber)
import Effect (Effect)
import Effect.Console (log)
import Paint (Color, Stroke, brighter, describe, remember, remembered, scaled, totalJoins)

type Size = { width :: Int, height :: Int }

grey :: Number -> Color
grey level = { r: round (level * 255.0), g: floor (level * 255.0), b: round (level * 200.0), a: 255 }

fromSize :: Size -> Color
fromSize size = { r: size.width, g: size.height, b: size.width + size.height, a: 255 }

channelSum :: Color -> Int
channelSum { r, g, b } = r + g + b

stroked :: Int -> Stroke
stroked index = { color: grey (toNumber index / 10.0), width: toNumber index, join: index * 3 }

main :: Effect Unit
main = do
  let color = grey 0.5
  log (describe color)
  log (describe (brighter color))
  log (describe (fromSize { width: 7, height: 9 }))
  log (show (channelSum color + color.a))
  let faded = color { a = color.a / 2, r = color.g - 1 }
  log (describe faded)
  let strokes = range 1 4 <#> stroked
  log (show (totalJoins strokes))
  log (show (sum (strokes <#> \stroke -> stroke.join + stroke.color.r)))
  log (show (length strokes))
  log (show (scaled (color.r + 2) 1.5 + 1))
  remember (totalJoins strokes * 2)
  count <- remembered
  log (show (count + 1))
