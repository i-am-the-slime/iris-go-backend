module Main where

import Prelude

import Data.Monoid.Additive (Additive(..))

newtype Outer a = Outer (Inner a)
  derive newtype (Show)

newtype Inner a = Inner a
  derive newtype (Show)

newtype Score a = Score (Sum a)
  derive (Semigroup, Monoid) via (Sum a)
  derive newtype (Show)

newtype Sum a = Sum a
  derive (Semigroup, Monoid) via (Additive a)
  derive newtype (Show)

newtype Labelled a = Labelled (Label a)
  derive newtype (Show)

data Label a = Label String a

instance Show a => Show (Label a) where
  show (Label name value) = name <> "=" <> show value

shown :: String
shown = show (Outer (Inner 1)) <> " " <> show (Score (Sum 1) <> Score (Sum 2) <> mempty) <> " " <> show (Labelled (Label "x" 2))
