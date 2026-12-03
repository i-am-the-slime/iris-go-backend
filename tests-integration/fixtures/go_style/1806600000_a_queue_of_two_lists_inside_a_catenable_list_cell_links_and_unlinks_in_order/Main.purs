module Main where

import Prelude

import Data.List (List(..), reverse)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (logShow)

data Queue a = Queue (List a) (List a)

data Cat a = CatNil | CatCons a (Queue (Cat a))

emptyQueue :: forall a. Queue a
emptyQueue = Queue Nil Nil

snoc :: forall a. Queue a -> a -> Queue a
snoc (Queue front back) value = Queue front (Cons value back)

unconsQueue :: forall a. Queue a -> Maybe (a /\ Queue a)
unconsQueue = case _ of
  Queue Nil Nil -> Nothing
  Queue Nil back -> unconsQueue (Queue (reverse back) Nil)
  Queue (Cons value front) back -> Just (value /\ Queue front back)

append :: forall a. Cat a -> Cat a -> Cat a
append CatNil right = right
append left CatNil = left
append (CatCons value queue) right = CatCons value (snoc queue right)

singleton :: forall a. a -> Cat a
singleton value = CatCons value emptyQueue

uncons :: forall a. Cat a -> Maybe (a /\ Cat a)
uncons = case _ of
  CatNil -> Nothing
  CatCons value queue -> Just (value /\ linkAll queue)
  where
  linkAll queue = case unconsQueue queue of
    Nothing -> CatNil
    Just (first /\ rest) -> append first (linkAll rest)

toArray :: forall a. Cat a -> Array a
toArray cat = case uncons cat of
  Nothing -> []
  Just (value /\ rest) -> [ value ] <> toArray rest

main :: Effect Unit
main = do
  let numbers = append (append (singleton 1) (singleton 2)) (append (singleton 3) (append (singleton 4) (singleton 5)))
  logShow (toArray numbers)
  logShow (toArray (append numbers numbers))
  logShow (toArray (CatNil :: Cat Int))
