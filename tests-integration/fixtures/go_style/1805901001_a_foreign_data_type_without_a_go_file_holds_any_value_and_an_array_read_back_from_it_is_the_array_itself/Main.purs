module Main where

import Prelude

import Data.Array (unsafeIndex)
import Data.Foldable (sum)
import Effect (Effect)
import Effect.Console (log)
import Partial.Unsafe (unsafePartial)
import Unsafe.Coerce (unsafeCoerce)

foreign import data BoxedArray :: Type

box :: Array Int -> BoxedArray
box = unsafeCoerce

readBoxed :: BoxedArray -> Int -> Int
readBoxed boxed index = unsafePartial (unsafeIndex (unsafeCoerce boxed :: Array Int) index)

sumBoxed :: BoxedArray -> Int -> Int
sumBoxed boxed size = go 0 0
  where
  go index total
    | index == size = total
    | otherwise = go (index + 1) (total + readBoxed boxed index)

main :: Effect Unit
main = do
  let boxed = box [ 3, 1, 4, 1, 5, 9, 2, 6 ]
  log (show (readBoxed boxed 5))
  log (show (sumBoxed boxed 8))
  log (show (sum (unsafeCoerce boxed :: Array Int)))
