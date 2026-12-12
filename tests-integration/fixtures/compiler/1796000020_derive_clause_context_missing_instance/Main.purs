module Main where

import Prelude

data Box a = Box a

newtype Boxed a = Boxed (Box a)
  derive newtype (Show)

data Plain = Plain

newtype Named = Named Plain
  derive newtype (Show)
