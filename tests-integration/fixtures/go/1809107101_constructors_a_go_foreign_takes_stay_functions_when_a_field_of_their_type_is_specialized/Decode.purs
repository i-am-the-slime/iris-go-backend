module Decode where

import Data.Function.Uncurried (Fn3, Fn4)

foreign import parseDigitImpl
  :: forall f
   . Fn3
       (forall a b. a -> f a b)
       (forall a b. b -> f a b)
       String
       (f String Int)

foreign import lookupImpl
  :: forall f
   . Fn4
       (forall a. f a)
       (forall a. a -> f a)
       Int
       (Array String)
       (f String)

foreign import firstOfImpl
  :: forall f
   . Fn3
       (forall x y. f x y -> x)
       (forall x y. f x y -> y)
       (Array (f String Int))
       String
