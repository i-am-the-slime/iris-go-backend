module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Traversable (sequence, traverse)
import Effect (Effect)
import Effect.Ref as Ref

doubledWhenNatural :: Array Int -> Maybe (Array Int)
doubledWhenNatural = traverse \number -> if number >= 0 then Just (number * 2) else Nothing

allPresent :: Array (Maybe Int) -> Maybe (Array Int)
allPresent = sequence

validated :: Array Int -> Either String (Array Int)
validated = traverse \number -> if number < 0 then Left "negative" else Right (number + 1)

main :: Effect { doubled :: Array (Maybe (Array Int)), present :: Maybe (Array Int), valid :: Array (Either String (Array Int)) }
main = do
  lowest <- Ref.new (-1)
  start <- Ref.read lowest
  let numbers = Array.range start 3
  pure
    { doubled: doubledWhenNatural <$> [ Array.drop 1 numbers, numbers ]
    , present: allPresent (Just <$> numbers)
    , valid: validated <$> [ Array.drop 1 numbers, numbers ]
    }
