module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, intercalate)
import Data.String (Pattern(..), joinWith, length, split)
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object as Object

wordsOf :: String -> Array String
wordsOf text = Array.filter (_ /= "") (split (Pattern ",") text)

inputs :: Array String
inputs = [ "", "a", "a,bb,ccc", ",,", "x,y" ]

escaped :: Int -> String -> String
escaped limit word
  | length word <= limit = word
  | otherwise = "\"" <> word <> "\""

consed :: String -> Array String -> String
consed first rest = joinWith " " (escaped 1 <$> Array.cons first rest)

snocced :: Array String -> String -> String
snocced initial final = joinWith "," (escaped 1 <$> Array.snoc initial final)

appended :: Array String -> Array String -> String
appended left right = joinWith "|" (escaped 2 <$> (left <> right))

concatenated :: Array (Array String) -> String
concatenated parts = joinWith ";" (escaped 1 <$> Array.concat parts)

intercalatedCons :: String -> Array String -> String
intercalatedCons first rest = intercalate ", " (escaped 2 <$> Array.cons first rest)

intercalatedAppend :: Array String -> Array String -> String
intercalatedAppend left right = intercalate "/" (escaped 1 <$> (left <> right))

plainAppended :: Array String -> Array String -> String
plainAppended left right = joinWith "+" (left <> right)

emptiesKept :: Array String -> Array String -> String
emptiesKept left right = joinWith "-" ((\word -> CodeUnits.drop 1 word) <$> (left <> right))

keysJoined :: Object.Object Int -> String
keysJoined object = joinWith "&" (escaped 1 <$> Object.keys object)

charsJoined :: String -> String
charsJoined text = joinWith "." (CodeUnits.singleton <$> CodeUnits.toCharArray text)

main :: Effect Unit
main = do
  for_ inputs \left -> for_ inputs \right -> do
    let leftWords = wordsOf left
    let rightWords = wordsOf right
    log ("cons " <> left <> " | " <> right <> ": [" <> consed left rightWords <> "]")
    log ("snoc: [" <> snocced leftWords right <> "]")
    log ("append: [" <> appended leftWords rightWords <> "]")
    log ("concat: [" <> concatenated [ leftWords, [], rightWords, leftWords ] <> "]")
    log ("intercalate cons: [" <> intercalatedCons left rightWords <> "]")
    log ("intercalate append: [" <> intercalatedAppend leftWords rightWords <> "]")
    log ("plain append: [" <> plainAppended leftWords rightWords <> "]")
    log ("empties kept: [" <> emptiesKept leftWords rightWords <> "]")
  log ("concat of empties: [" <> concatenated [ [], [], [] ] <> "]")
  log ("concat of none: [" <> concatenated [] <> "]")
  log ("keys: [" <> keysJoined (Object.fromHomogeneous { a: 1, bb: 2, c: 3 }) <> "]")
  log ("no keys: [" <> keysJoined Object.empty <> "]")
  log ("chars: [" <> charsJoined "héllo" <> "]")
