module Main where

import Prelude

import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (uncons)
import Effect (Effect)
import Effect.Console (log)

newtype Trie = Trie { passing :: Int, children :: Map Char Trie }

emptyTrie :: Trie
emptyTrie = Trie { passing: 0, children: Map.empty }

insertWord :: String -> Trie -> Trie
insertWord word (Trie node) = case uncons word of
  Nothing -> Trie node
  Just { head: letter, tail: rest } -> Trie node { children = Map.alter (Just <<< insertWord rest <<< passedThrough) letter node.children }
  where
  passedThrough existing = do
    let Trie child = fromMaybe emptyTrie existing
    Trie child { passing = child.passing + 1 }

scoreAlong :: String -> Trie -> Int
scoreAlong word (Trie { children }) = case uncons word of
  Nothing -> 0
  Just { head: letter, tail: rest } -> case Map.lookup letter children of
    Nothing -> 0
    Just child@(Trie { passing }) -> passing + scoreAlong rest child

main :: Effect Unit
main = do
  log "-- two words added to one trie each make a version of their own"
  let base = insertWord "ab" emptyTrie
  let left = insertWord "abc" base
  let right = insertWord "abd" base
  log (show [ scoreAlong "abc" base, scoreAlong "abd" base, scoreAlong "abc" left, scoreAlong "abd" left, scoreAlong "abc" right, scoreAlong "abd" right ])
  log "-- the trie they share still holds one word"
  log (show (scoreAlong "ab" base))
