module Main where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, un)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log, logShow)

-- A newtype that holds itself through a Maybe and through the values of a map.
newtype Tree = Tree { label :: String, left :: Maybe Tree, named :: Map String Tree }

derive instance Newtype Tree _
derive instance Eq Tree

instance Show Tree where
  show value = "(Tree " <> show (un Tree value) <> ")"

defaultTree :: Tree
defaultTree = Tree { label: "", left: Nothing, named: Map.empty }

-- The record of a Tree is built straight inside a Just.
sample :: Maybe Tree
sample = Just (Tree { label: "root", left: Just (leaf "l"), named: Map.fromFoldable [ "n" /\ leaf "named" ] })
  where
  leaf label = Tree ((un Tree defaultTree) { label = label })

-- And inside a Tuple, next to a map of its own.
paired :: Tuple (Map Int Int) (Maybe Tree)
paired = Tuple (Map.singleton 1 2) (Just (Tree { label: "p", left: Nothing, named: Map.singleton "q" defaultTree }))

newtype Node = Node { children :: Map Int Node, next :: Maybe Node }

size :: Node -> Int
size (Node node) = 1 + Array.length (Array.fromFoldable (Map.keys node.children)) + maybe0 node.next
  where
  maybe0 = case _ of
    Nothing -> 0
    Just next -> size next

nodes :: Maybe Node
nodes = Just (Node { next: Just (child 1), children: Map.singleton 1 (child 2) })
  where
  child n = Node { next: Nothing, children: Map.singleton n (Node { next: Nothing, children: Map.empty }) }

grown :: Maybe Tree -> Maybe Tree
grown = map \(Tree tree) -> Tree tree { named = Map.insert "grown" defaultTree tree.named }

main :: Effect Unit
main = do
  logShow sample
  logShow (sample == sample)
  logShow (grown sample)
  logShow paired
  logShow (map size nodes)
  log (show (map (\(Tree tree) -> Array.fromFoldable (Map.keys tree.named)) (grown sample)))
