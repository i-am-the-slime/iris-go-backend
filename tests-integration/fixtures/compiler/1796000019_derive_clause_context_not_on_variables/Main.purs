module Main where

import Prelude

newtype App :: (Type -> Type) -> Type -> Type
newtype App f a = App (f a)
  derive (Show) via (f a)
