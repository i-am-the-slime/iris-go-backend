module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.String (Pattern(..), contains, joinWith)
import Data.String as String
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

csvField :: String -> String
csvField text = if contains (Pattern ",") text then "\"" <> text <> "\"" else text

main :: Effect Unit
main = do
  text <- Ref.new "id,name,region\n"
  for_ (Array.range 1 6) \id -> do
    let name = if id `mod` 3 == 0 then "last, first" else "first last"
    let region = if id `mod` 2 == 0 then "asia, pacific" else "north"
    Ref.modify_ (_ <> (show id <> "," <> csvField name <> "," <> csvField region <> "\n")) text
  path <- Ref.new ""
  for_ [ "api", "users", "7", "comments" ] \segment -> do
    soFar <- Ref.read path
    Ref.modify_ (_ <> (if soFar /= "" then "/" <> segment else segment)) path
  Ref.read text >>= log
  Ref.read path >>= log
  log (show (String.length (joinWith "" [ "a", "", "😀", "", "b" ])))
