module Main where

import Prelude

import Data.Array (concatMap, filter, length, (..))
import Data.Array as Array
import Effect (Effect)
import Effect.Console (logShow)

newtype Row = Row Int

derive newtype instance Eq Row

placements :: Int -> Int -> Array (Array Row)
placements size columns
  | columns <= 0 = [ [] ]
  | otherwise = concatMap addRow (placements size (columns - 1))
      where
      addRow placed = map (\row -> Array.cons row placed) (filter (notIn placed) (rows size))

notIn :: Array Row -> Row -> Boolean
notIn placed row = not (Array.elem row placed)

rows :: Int -> Array Row
rows size = Row <$> (1 .. size)

main :: Effect Unit
main = do
  let celsius = map (\i -> i * 10) (1 .. 7)
  logShow (map (\c -> c * 9 / 5 + 32) celsius)
  logShow (length celsius)
  logShow (length (placements 5 3))
