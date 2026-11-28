module Main where

import Prelude

import Data.Array ((..))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldM)
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Console (logShow)
import Effect.Ref as Ref

sumUntilNegative :: Array Int -> Either Int Int
sumUntilNegative = foldM (\total number -> if number < 0 then Left number else Right (total + number)) 0

halvedWhenEven :: Int -> Maybe Int
halvedWhenEven number = if number `mod` 2 == 0 then Just (number / 2) else Nothing

squaredBelowTen :: Int -> Either String Int
squaredBelowTen number = if number < 10 then Right (number * number) else Left ("too large: " <> show number)

main :: Effect Unit
main = do
  zero <- Ref.read =<< Ref.new 0
  let shifted = map (_ + zero)
  logShow (sumUntilNegative (shifted [ 1, 2, 3 ]))
  logShow (sumUntilNegative (shifted [ 1, -2, -3 ]))
  logShow (sumUntilNegative (shifted []))
  logShow (traverse halvedWhenEven (shifted [ 2, 4, 6 ]))
  logShow (traverse halvedWhenEven (shifted [ 2, 3, 6 ]))
  logShow (traverse halvedWhenEven (shifted []))
  logShow (traverse squaredBelowTen (zero .. 4))
  logShow (traverse squaredBelowTen (8 .. (12 + zero)))
  logShow (traverse squaredBelowTen (Array.replicate (3 + zero) 2))
