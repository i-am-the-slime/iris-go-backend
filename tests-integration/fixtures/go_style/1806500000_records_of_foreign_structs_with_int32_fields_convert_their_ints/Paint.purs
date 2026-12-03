module Paint where

import Prelude

import Effect (Effect)

type Color = { r :: Int, g :: Int, b :: Int, a :: Int }

type Stroke = { color :: Color, width :: Number, join :: Int }

foreign import describe :: Color -> String
foreign import brighter :: Color -> Color
foreign import totalJoins :: Array Stroke -> Int
foreign import scaled :: Int -> Number -> Int
foreign import remember :: Int -> Effect Unit
foreign import remembered :: Effect Int
