module Main where

import Prelude

import Data.Either (Either(..), either)
import Data.String as String
import Effect (Effect)
import Effect.Console (log)

data Tree = Tip | Fork Tree (Either String Int) (Either String Int) Tree

main :: Effect Unit
main = do
  let tree = Fork (Fork Tip (Right 4) (Left "near") Tip) (Left "lost") (Right 6) (Fork Tip (Right 9) (Right 1) Tip)
  log (show (score 1 3 tree))
  log (show (score 5 0 (Fork tree (Left "gone") (Left "away") tree)))

score :: Int -> Int -> Tree -> Int
score depth carried = case _ of
  Tip -> depth + carried
  Fork left first second right -> step depth first (step depth second carried left) right

step :: Int -> Either String Int -> Int -> Tree -> Int
step depth outcome carried tree = depth * worth outcome + score (depth + 1) carried tree

worth :: Either String Int -> Int
worth = either String.length identity
