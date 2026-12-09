module Main where

import Prelude

import Data.Foldable (class Foldable, foldMapDefaultL, foldl, foldr)
import Data.Traversable (class Traversable, sequenceDefault, traverse)

-- A parser-like newtype over a plain function, whose binds answer lambdas.
newtype State a = State (Int -> { value :: a, state :: Int })

runState :: forall a. State a -> Int -> { value :: a, state :: Int }
runState (State run) = run

instance Functor State where
  map f (State run) = State \s -> case run s of
    { value, state } -> { value: f value, state }

instance Apply State where
  apply (State runF) (State runA) = State \s -> case runF s of
    { value: f, state } -> case runA state of
      { value, state: s' } -> { value: f value, state: s' }

instance Applicative State where
  pure value = State \state -> { value, state }

instance Bind State where
  bind (State run) next = State \s -> case run s of
    { value, state } -> runState (next value) state

instance Monad State

tick :: State Int
tick = State \s -> { value: s, state: s + 1 }

data Syntax a = Lit Int | Pair a a | Many (Array a)

instance Functor Syntax where
  map f = case _ of
    Lit n -> Lit n
    Pair a b -> Pair (f a) (f b)
    Many xs -> Many (map f xs)

instance Foldable Syntax where
  foldl f z = case _ of
    Lit _ -> z
    Pair a b -> f (f z a) b
    Many xs -> foldl f z xs
  foldr f z = case _ of
    Lit _ -> z
    Pair a b -> f a (f b z)
    Many xs -> foldr f z xs
  foldMap f = foldMapDefaultL f

instance Traversable Syntax where
  traverse f = case _ of
    Lit n -> pure (Lit n)
    Pair a b -> Pair <$> f a <*> f b
    Many xs -> Many <$> traverse f xs
  sequence = sequenceDefault

newtype Node = Node (Syntax Node)

-- Each call binds its children's closures before the lambda that takes the
-- state; every call passes the state too, so the state is a parameter.
renumber :: Node -> State Node
renumber (Node syntax) = case syntax of
  Lit _ -> Node <<< Lit <$> tick
  _ -> Node <$> traverse renumber syntax

total :: Node -> Int
total (Node syntax) = case syntax of
  Lit n -> n
  Pair a b -> total a * 3 + total b
  Many xs -> foldl (\acc x -> acc * 7 + total x) 1 xs

tree :: Int -> Node
tree depth
  | depth <= 0 = Node (Lit 0)
  | otherwise = Node (Pair (tree (depth - 1)) (Node (Many [ tree (depth - 2), Node (Lit 9) ])))

main :: Int -> { total :: Int, state :: Int }
main depth = case runState (renumber (tree depth)) 100 of
  { value, state } -> { total: total value, state }
