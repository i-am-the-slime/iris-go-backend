module Main where

import Prelude

import Data.Array as Array
import Data.Eq.Generic (genericEq)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Ord.Generic (genericCompare)
import Data.Show.Generic (genericShow)
import Effect (Effect)
import Effect.Console (log)

newtype Desc = Desc Int

instance Eq Desc where
  eq (Desc a) (Desc b) = a == b

instance Ord Desc where
  compare (Desc a) (Desc b) = compare b a

instance Show Desc where
  show (Desc a) = "Desc " <> show a

data Shape
  = Dot
  | Circle Number
  | Box Int Desc
  | Tagged String (Maybe Int) Boolean

derive instance Generic Shape _

instance Eq Shape where
  eq = genericEq

instance Ord Shape where
  compare = genericCompare

instance Show Shape where
  show = genericShow

data Pair a = Pair a a

derive instance Generic (Pair a) _

instance Eq a => Eq (Pair a) where
  eq = genericEq

instance Ord a => Ord (Pair a) where
  compare = genericCompare

data One = One Int String

derive instance Generic One _

instance Eq One where
  eq = genericEq

instance Ord One where
  compare = genericCompare

shapes :: Array Shape
shapes =
  [ Tagged "b" (Just 2) true, Box 1 (Desc 5), Dot, Circle 2.5, Box 1 (Desc 9), Tagged "b" Nothing true
  , Circle 1.0, Tagged "a" (Just 3) false, Box 0 (Desc 1), Dot, Tagged "b" (Just 2) false, Box 1 (Desc 5)
  ]

main :: Effect Unit
main = do
  log (show (Array.sort shapes))
  log (show (Array.nub shapes))
  log (show (map (\s -> Array.length (Array.filter (_ == s) shapes)) shapes))
  log (show (compare (Pair 1 2) (Pair 1 3)) <> " " <> show (Pair "x" "y" == Pair "x" "y") <> " " <> show (compare (Pair 2 0) (Pair 1 9)))
  log (show (compare (One 1 "b") (One 1 "a")) <> " " <> show (One 2 "q" == One 2 "q") <> " " <> show (One 2 "q" /= One 2 "r"))
  log (show (max Dot (Circle 0.0)) <> " " <> show (min (Box 3 (Desc 1)) (Box 3 (Desc 2))))
