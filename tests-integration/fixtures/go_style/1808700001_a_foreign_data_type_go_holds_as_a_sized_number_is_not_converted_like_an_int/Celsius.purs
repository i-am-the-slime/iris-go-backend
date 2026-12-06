module Celsius
  ( Celsius
  , fromInt
  , toInt
  , warmer
  , tenths
  , freezing
  ) where

foreign import data Celsius :: Type

foreign import fromInt :: Int -> Celsius
foreign import toInt :: Celsius -> Int
foreign import warmer :: Celsius -> Int -> Celsius
foreign import tenths :: Celsius -> Int
foreign import freezing :: Celsius
