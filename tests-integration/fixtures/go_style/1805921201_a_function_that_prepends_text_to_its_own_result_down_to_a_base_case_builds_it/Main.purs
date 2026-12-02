module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console (log)
import Indent (indent, indentTwoBases)

indenters :: Array (Int -> String)
indenters = [ indent, indentTwoBases ]

main :: Effect Unit
main = do
  for_ indenters \indenter -> do
    for_ [ 3, 1, 0 ] \depth -> log ("[" <> indenter depth <> "]")
  log (show (Array.length indenters))
