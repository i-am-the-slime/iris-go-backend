module Main where

import Prelude

import Data.Either (Either(..), either)
import Data.Foldable (elem, foldl)
import Data.List as List
import Effect (Effect)
import Effect.Aff as Aff
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Exception as Exception

describe :: Boolean -> String
describe value = "Boolean:" <> show value <> (if value then "!" else "?")

main :: Effect Unit
main = do
  log (foldl (\acc _ -> describe (elem (Left "a" :: Either String String) [ Left "b", Right acc, Left acc ])) "a" (List.fromFoldable [ 1, 2 ]))
  Aff.launchAff_ do
    liftEffect (log "aff start")
    result <- Aff.try (Aff.throwError (Aff.error "boom") :: Aff.Aff Char)
    liftEffect (log (either (\err -> "aff error: " <> Exception.message err) show result))
    liftEffect (log "aff end")
