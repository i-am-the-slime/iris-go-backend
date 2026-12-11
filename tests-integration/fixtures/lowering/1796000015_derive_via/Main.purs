module Main where

newtype Wrap a = Wrap (Array a)
  derive (Functor) via Array
  derive (Semigroup) via (Array a)
  derive (Monoid) via (Array b)

derive via (Additive a) instance Semiring a => Semigroup (Total a)
derive via (Additive b) instance Semigroup (Total a)
