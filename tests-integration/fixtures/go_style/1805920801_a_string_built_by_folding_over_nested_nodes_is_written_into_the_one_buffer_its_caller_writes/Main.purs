module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Effect (Effect)
import Effect.Console (log)

data Node
  = Text String
  | Count Int
  | Block String (Array Node)
  | Repeat Int (Array Node)

render :: Array Node -> String
render = foldMap renderNode
  where
  renderNode = case _ of
    Text text -> text
    Count count -> show count
    Block name children -> "<" <> name <> ">" <> render children <> "</" <> name <> ">"
    Repeat times children -> foldMap (\_ -> render children) (Array.replicate times unit)

framed :: Array Node -> String
framed nodes = foldl (\text node -> text <> "|" <> render [ node ]) "start" nodes

main :: Effect Unit
main = do
  let page = [ Text "a", Block "b" [ Count 1, Repeat 3 [ Text "x", Count 2 ] ], Repeat 0 [ Text "never" ], Text "é𝒜" ]
  log (render page)
  log (render [])
  log (framed page)
  log (show (Array.length (Array.filter (_ == render page) [ render page, framed page ])))
