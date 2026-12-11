module Main where

import Prelude

import Control.Monad.State (State, execState, get, put)
import Control.Monad.State.Class (class MonadState)
import Data.Array as Array
import Data.Foldable (class Foldable, fold, foldMap)
import Data.HashMap as HashMap
import Data.HashSet as HashSet
import Data.Hashable (class Hashable)
import Data.Monoid.Additive (Additive(..))
import Data.Monoid.Multiplicative (Multiplicative(..))
import Data.Newtype (class Newtype, unwrap)
import Data.Ord.Max (Max(..))
import Data.Tuple.Nested ((/\))

newtype UserId = UserId Int
  derive newtype (Eq, Ord, Show, Hashable, Semiring)

newtype Score = Score Int
  derive (Semigroup, Monoid) via (Additive Int)
  derive newtype (Eq, Ord, Show)

newtype Factor = Factor Int
  derive (Semigroup, Monoid) via (Multiplicative Int)
  derive newtype (Show)

newtype Highest = Highest Int
  derive (Semigroup) via (Max Int)
  derive newtype (Show)

newtype Names a = Names (Array a)
  derive newtype (Semigroup, Monoid, Functor, Foldable)
  derive (Newtype)

newtype Counter a = Counter (State Int a)
  derive newtype (Functor, Apply, Applicative, Bind, Monad, MonadState)

newtype Total a = Total a

derive via (Additive a) instance Semiring a => Semigroup (Total a)

derive newtype instance Show a => Show (Total a)

report :: Array String
report =
  [ "-- derive newtype: user ids as hash map keys"
  , (show (Array.sort (HashMap.keys (HashMap.insertWith (+) (UserId 1) 4 visits))))
  , (show (HashMap.lookup (UserId 1) (HashMap.insertWith (+) (UserId 1) 4 visits)))
  , (show (HashSet.size (HashSet.fromArray [ UserId 1, UserId 1, UserId 2 + one ])))
  , "-- derive via: monoids from wrappers"
  , (show (foldMap Score [ 1, 2, 3, 4 ]))
  , (show (fold [ Factor 2, Factor 3, Factor 7 ]))
  , (show (Highest 3 <> Highest 9 <> Highest 4))
  , (show ((Score 5 > Score 4) /\ (mempty :: Score)))
  , "-- derive newtype on a parameterised newtype"
  , (show (unwrap (map (_ <> "!") (Names [ "ada" ] <> mempty <> Names [ "grace" ]))))
  , (show (Array.length (Array.fromFoldable (Names [ 1, 2, 3 ]))))
  , "-- derive newtype for a monad with a functional dependency"
  , (show (execState (case count *> count *> count of Counter state -> state) 10))
  , "-- standalone derive via with a constraint"
  , (show (Total 20 <> Total 22))
  , (show (Total 1.5 <> Total 2.0))
  ]
  where
  visits = HashMap.fromArrayBy identity (const 1) [ UserId 3, UserId 1, UserId 2 ]
  count = do
    n <- get
    put (n + 1)
