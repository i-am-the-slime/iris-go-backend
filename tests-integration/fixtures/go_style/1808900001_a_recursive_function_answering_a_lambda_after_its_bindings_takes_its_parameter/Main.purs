module Main where

import Prelude

import Control.Monad.State (State, evalState, get, put)
import Data.Foldable (foldl)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)

data Tree = Leaf Int | Node Tree Tree | Many (Array Tree)

instance Show Tree where
  show (Leaf x) = "(Leaf " <> show x <> ")"
  show (Node l r) = "(Node " <> show l <> " " <> show r <> ")"
  show (Many ts) = "(Many " <> show ts <> ")"

leaves :: Tree
leaves = Node (Node (Leaf 1) (Leaf 2)) (Node (Leaf 3) (Leaf 4))

sample :: Tree
sample = Node (Many [ Leaf 1, Node (Leaf 2) (Leaf 3) ]) (Node (Leaf 4) (Many []))

-- A State pass: the answer is a lambda behind the closures of the recursive
-- calls, and every call gives the state too.
number :: Tree -> State Int Tree
number = case _ of
  Leaf x -> do
    n <- get
    put (n + 1)
    pure (Leaf (x * 10 + n))
  Node l r -> do
    l' <- number l
    r' <- number r
    pure (Node l' r')
  Many ts -> Many <$> traverse number ts

-- A plain function written as a lambda after its recursive calls.
sumFrom :: Tree -> Int -> Int
sumFrom tree = case tree of
  Leaf x -> \s -> s * 3 + x
  Node l r ->
    let
      left = sumFrom l
      right = sumFrom r
    in
      \s -> right (left s + 1)
  Many ts -> \s -> foldl (\acc t -> sumFrom t acc) (s + 7) ts

-- The work before the lambda is counted, so that a closure built once and
-- called twice is told apart from one built anew for each call.
counted :: Ref Int -> Tree -> Int -> Int
counted ref tree = case tree of
  Leaf x ->
    let
      seen = unsafePerformEffect (Ref.modify (_ + 1) ref)
    in
      \s -> s + x + (if seen > 1000000 then 1 else 0)
  Node l r ->
    let
      left = counted ref l
      right = counted ref r
    in
      \s -> right (left s)
  Many _ -> \s -> s

-- The same, only ever called with the state too.
tally :: Ref Int -> Tree -> Int -> Int
tally ref tree = case tree of
  Leaf x ->
    let
      seen = unsafePerformEffect (Ref.modify (_ + 1) ref)
    in
      \s -> s + x + (if seen > 1000000 then 1 else 0)
  Node l r ->
    let
      left = tally ref l
      right = tally ref r
    in
      \s -> right (left s)
  Many _ -> \s -> s

-- The closure for the left subtree is called twice.
twice :: Ref Int -> Tree -> Int -> Int
twice ref tree = case tree of
  Leaf x ->
    let
      seen = unsafePerformEffect (Ref.modify (_ + 1) ref)
    in
      \s -> s + x + (if seen > 1000000 then 1 else 0)
  Node l r ->
    let
      left = twice ref l
    in
      \s -> left (left s) + case r of
        Leaf y -> y
        _ -> 0
  Many _ -> \s -> s

main :: Effect Unit
main = do
  trees <- Ref.new [ sample, leaves, Many [ leaves, Leaf 5 ] ]
  ts <- Ref.read trees
  log (show (ts <#> \t -> evalState (number t) 0))
  log (show (ts <#> \t -> sumFrom t 2))
  ref <- Ref.new 0
  let shared = counted ref leaves
  log (show (Tuple (shared 1) (shared 2)))
  Ref.read ref >>= show >>> log
  log (show (counted ref leaves 5))
  Ref.read ref >>= show >>> log
  tallyRef <- Ref.new 0
  log (show (ts <#> \t -> tally tallyRef t 3))
  Ref.read tallyRef >>= show >>> log
  twiceRef <- Ref.new 0
  log (show (twice twiceRef leaves 1))
  Ref.read twiceRef >>= show >>> log
