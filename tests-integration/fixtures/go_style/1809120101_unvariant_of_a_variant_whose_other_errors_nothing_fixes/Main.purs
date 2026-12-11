module Main where

import Prelude

import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Data.Either (Either(..))
import Data.Symbol (reflectSymbol)
import Data.Variant (Unvariant(..), Variant, inj, unvariant)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (Error, error)
import Type.Proxy (Proxy(..))

type Action errors a = ExceptT (Variant (exception :: Error | errors)) Effect a

main :: Effect Unit
main = do
  outcome (halve 4) >>= log
  outcome (halve 3) >>= log
  outcome (pure "plain" :: Action (notFound :: Int) String) >>= log
  outcome (throwError (inj (Proxy @"notFound") 7) :: Action (notFound :: Int) String) >>= log

outcome :: forall errors a. Show a => Action errors a -> Effect String
outcome action = runExceptT action <#> case _ of
  Right result -> "succeeded with " <> show result
  Left failure -> "failed with " <> variantLabel failure <> " " <> pipedLabel failure

halve :: forall errors. Int -> Action errors Int
halve number
  | number `mod` 2 == 0 = pure (number / 2)
  | otherwise = throwError (inj (Proxy @"exception") (error "odd"))

variantLabel :: forall row. Variant row -> String
variantLabel variant = case unvariant variant of
  Unvariant withLabel -> withLabel \label _ -> reflectSymbol label

pipedLabel :: forall row. Variant row -> String
pipedLabel variant = unvariant variant # \(Unvariant withLabel) -> withLabel \label _ -> "(" <> reflectSymbol label <> ")"
