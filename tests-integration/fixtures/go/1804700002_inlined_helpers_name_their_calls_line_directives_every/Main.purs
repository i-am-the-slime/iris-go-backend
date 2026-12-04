module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref (Ref)
import Effect.Ref as Ref

type Order = { customer :: String, lines :: Array Int }

decode :: String -> Either String Order
decode text = if text == "" then Left "empty" else Right { customer: text, lines: [ 1, 2 ] }

checkOrder :: Order -> Either String Unit
checkOrder { customer, lines } = do
  when (customer == "nobody") (Left "no customer")
  when (Array.null lines) (Left "no lines")

linesOf :: String -> Either String Int
linesOf text = do
  order <- decode text
  checkOrder order
  pure (Array.length order.lines)

twice :: Int -> Int
twice n = n * 2

addItem :: Ref (Array String) -> Ref String -> Effect Unit
addItem items input = do
  text <- Ref.read input
  unless (text == "") (Ref.modify_ (_ <> [ text ]) items)
  Ref.write "" input

main :: Effect Unit
main = do
  items <- Ref.new []
  input <- Ref.new "milk"
  addItem items input
  added <- Ref.read items
  when (added /= [ "milk" ]) do
    throw "the item is missing"
  counter <- Ref.new 3
  count <- Ref.read counter
  when (twice count /= 6) do
    throw "twice is wrong"
  name <- Ref.read input
  when (either identity show (linesOf (name <> "shop")) /= "2") do
    throw "the lines are wrong"
