module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldM)
import Effect (Effect)
import Effect.Ref as Ref

sumUntilNegative :: Array Int -> Either Int Int
sumUntilNegative = foldM (\total number -> if number < 0 then Left number else Right (total + number)) 0

main :: Effect (Array (Either Int Int))
main = do
  lowest <- Ref.new (-1)
  start <- Ref.read lowest
  let numbers = Array.range start 3
  pure (sumUntilNegative <$> [ Array.drop 1 numbers, numbers ])
