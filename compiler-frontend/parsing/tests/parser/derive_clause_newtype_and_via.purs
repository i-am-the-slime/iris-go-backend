module DeriveClauseNewtypeAndVia where

newtype Score = Score Int
  derive newtype (Semigroup) via (Additive Int)
