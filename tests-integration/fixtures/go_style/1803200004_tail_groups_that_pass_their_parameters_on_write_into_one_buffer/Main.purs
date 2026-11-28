module Main where

import Prelude

import Data.String (joinWith)
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)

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

main :: Effect Unit
main = do
  log "-- members that pass their value on write into one buffer"
  log (render (List [ Number 1, Text "zwei", List [], List [ Number (-3), List [ Text "ü" ] ] ]))
  log (renderScalar (List [ Number 4 ]))
  log (renderScalar (Text ""))
  log "-- members that change their arguments still loop"
  log (evenSteps 7 "")
  log (show (CodeUnits.length (evenSteps 20000 "")))
