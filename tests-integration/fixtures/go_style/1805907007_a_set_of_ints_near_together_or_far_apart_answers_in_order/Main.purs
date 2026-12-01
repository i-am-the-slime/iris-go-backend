module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr)
import Data.Map as Map
import Data.Set as Set
import Data.Unfoldable (replicate)
import Effect (Effect)
import Effect.Console (log)

spread :: Int -> Int -> Array Int
spread step count = Array.mapWithIndex (\i _ -> (i * step) `mod` 7919 - 3000) (replicate count unit)

described :: Set.Set Int -> String
described s =
  show (Set.size s) <> " " <> show (Set.findMin s) <> " " <> show (Set.findMax s)
    <> " sum " <> show (foldl (+) 0 s)
    <> " first " <> show (Array.take 5 (Set.toUnfoldable s :: Array Int))
    <> " last " <> show (foldr (\x kept -> if Array.length kept < 3 then Array.snoc kept x else kept) [] s)

main :: Effect Unit
main = do
  let near = Set.fromFoldable (spread 3 900)
  let far = Set.fromFoldable (spread 1000003 900 <> [ 1000000000, -1000000000 ])
  log (described near)
  log (described far)
  log (described (Set.union near far))
  log (described (Set.intersection near far))
  log (described (Set.difference far near))
  let marks = foldl (\m k -> Map.insert k unit m) Map.empty [ 40, 8, -16, 1024, 8 ]
  log (show (Map.lookupLT 40 marks) <> show (Map.lookupGE 41 marks) <> show (Map.keys (Map.delete 8 marks)))
  log (show (Set.member (-16) (Set.fromFoldable [ -16, -15, 64 ])) <> show (Set.toUnfoldable (Set.delete 64 (Set.fromFoldable [ -16, -15, 64 ])) :: Array Int))
