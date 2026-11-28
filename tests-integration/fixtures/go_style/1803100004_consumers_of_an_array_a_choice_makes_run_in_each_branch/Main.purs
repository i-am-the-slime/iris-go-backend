module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr, for_)
import Effect (Effect)
import Effect.Console (log)

bestOffset :: Int -> Int
bestOffset position = foldl (\best offset -> max best ((offset * 7) `mod` 11)) (-1) (if position == 0 then [] else Array.range 1 (min position 9))

spelledDown :: Int -> String
spelledDown count = foldr (\number text -> text <> show number) "" (if count < 0 then Array.range count (-1) else Array.range 1 count)

evensFrom :: Int -> Array Int
evensFrom limit = Array.filter (\number -> number `mod` 2 == 0) (if limit > 10 then Array.range 10 limit else Array.range limit 0)

squaresOf :: Int -> Array Int
squaresOf choice = map (\number -> number * number) case choice of
  0 -> []
  1 -> Array.range 1 3
  _
    | choice < 0 -> Array.range choice (-1) <#> (_ * 2)
    | otherwise -> Array.filter (_ > 2) (Array.range 1 choice)

pairsOf :: Boolean -> Array Int
pairsOf skipped = (if skipped then [] else Array.range 1 3) >>= \number -> [ number, -number ]

anyLarge :: Int -> Boolean
anyLarge count = Array.any (_ > 4) (if count > 0 then Array.range 1 count else [])

allSmall :: Int -> Boolean
allSmall count = Array.all (_ < 4) (if count > 0 then Array.range 1 count else [])

main :: Effect Unit
main = do
  log (show [ bestOffset 0, bestOffset 1, bestOffset 5, bestOffset 40 ])
  log (spelledDown 4 <> " " <> spelledDown (-3) <> " " <> spelledDown 0)
  log (show (evensFrom 14) <> " " <> show (evensFrom 3) <> " " <> show (evensFrom (-4)))
  log (show (squaresOf 0) <> " " <> show (squaresOf 1) <> " " <> show (squaresOf (-2)) <> " " <> show (squaresOf 5))
  log (show (pairsOf true) <> " " <> show (pairsOf false))
  log (show [ anyLarge 0, anyLarge 4, anyLarge 5, allSmall 0, allSmall 3, allSmall 4 ])
  for_ (if bestOffset 0 < 0 then [] else Array.range 1 3) \number -> log ("never " <> show number)
  for_ (if bestOffset 3 < 0 then [] else Array.range 3 1) \number -> log ("counted " <> show number)
