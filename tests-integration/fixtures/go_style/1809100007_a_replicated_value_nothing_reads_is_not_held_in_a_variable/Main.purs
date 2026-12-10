module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Aff as Aff
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Ref as Ref

main :: Effect Unit
main = do
  cell <- Ref.new 1.0
  previous <- Ref.modify (foldl (\acc _ -> acc) (\_ -> 0.5) (Array.replicate 3 (Left 1.0 :: Either Number Char))) cell
  log (show previous)
  Aff.launchAff_ do
    fiber <- Aff.forkAff (pure 'a')
    value <- Aff.joinFiber fiber
    liftEffect (log (show value))
