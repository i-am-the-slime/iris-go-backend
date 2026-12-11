module Main where

class Equal a

newtype Box a = Box a

newtype Colour = Colour Int
  derive newtype (Equal)
  derive (Equal) via (Box Int)

derive via (Box Int) instance Equal Int

via :: forall via. via -> via
via via = via

-- semantic tokens
