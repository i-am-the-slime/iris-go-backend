module DeriveViaDeclaration where

derive via (Additive Int) instance Semigroup Score
derive via (Additive a) instance Semiring a => Semigroup (Total a)
derive newtype instance Show Score
