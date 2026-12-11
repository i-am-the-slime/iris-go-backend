module Main where

import Prelude

via :: { via :: Int } -> Int
via { via } = via + 1

viaType :: forall via. via -> via
viaType via = case via of
  via' -> via'

viaRecord :: { via :: Int }
viaRecord = { via: via { via: 1 } }

viaLabel :: Int
viaLabel = viaRecord.via
