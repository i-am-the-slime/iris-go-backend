module Main where

import Prelude

import Data.Foldable (for_)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

-- | Recursive, so that its pair is built and read apart.
request :: String -> String /\ String
request path
  | CodeUnits.length path > 40 = request (CodeUnits.drop 1 path)
  | otherwise = "GET" /\ path

route :: String -> { method :: String, path :: String }
route path
  | CodeUnits.length path > 40 = route (CodeUnits.drop 1 path)
  | otherwise = { method: "GET", path }

main :: Effect Unit
main = do
  stored <- Ref.new [ "/a/b", "é/x", "", "x", "😀rest", "ab" ]
  paths <- Ref.read stored
  for_ paths \path -> do
    let found = route path
    let rest = CodeUnits.drop 1 found.path
    log (found.method <> " " <> show rest <> " " <> show (CodeUnits.length rest))
  for_ paths \path -> do
    let method /\ whole = request path
    log (method <> " " <> show (CodeUnits.drop 2 whole) <> " " <> show (CodeUnits.take 1 whole))
