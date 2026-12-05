module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Ref as Ref

type Report = Either String Int -> Effect Unit

parse :: String -> Either String Int
parse = case _ of
  "one" -> Right 1
  "two" -> Right 2
  word -> Left word

each :: Report -> Array String -> Effect Unit
each report words = do
  report (Right (Array.length words))
  void $ Array.foldM (\_ word -> report (parse word)) unit words
  report (Left "done")

main :: Effect (Array String)
main = do
  seen <- Ref.new []
  let note line = Ref.modify_ (_ <> [ line ]) seen
  let
    reporters :: Array Report
    reporters =
      [ case _ of
          Left word -> note ("unknown " <> word)
          Right n -> note ("number " <> show n)
      , \result -> note (show result)
      ]
  current <- Ref.new (\_ -> pure unit)
  void $ Array.foldM
    ( \_ report -> do
        Ref.write report current
        chosen <- Ref.read current
        each chosen [ "one", "three" ]
    )
    unit
    reporters
  Ref.read seen
