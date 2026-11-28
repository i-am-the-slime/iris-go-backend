module Main where

import Prelude

import Data.String (joinWith)

data Value
  = Number Int
  | Text String
  | List (Array Value)

render :: Value -> String
render = case _ of
  List items -> "[" <> joinWith "," (items <#> render) <> "]"
  scalar -> renderScalar scalar

renderScalar :: Value -> String
renderScalar = case _ of
  Number number -> show number
  Text text -> "'" <> text <> "'"
  container -> render container

evenSteps :: Int -> String -> String
evenSteps count steps = if count <= 0 then steps else oddSteps (count - 1) (steps <> "e")

oddSteps :: Int -> String -> String
oddSteps count steps = if count <= 0 then steps else evenSteps (count - 1) (steps <> "o")

main :: Array String
main = [ render (List [ Number 1, Text "zwei", List [ Number (-3) ] ]), evenSteps 3 "" ]
