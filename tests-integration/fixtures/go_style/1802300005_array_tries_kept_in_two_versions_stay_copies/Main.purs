module Main where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (uncons)
import Effect (Effect)
import Effect.Console (log)

newtype Trie = Trie { passing :: Int, children :: Array (Maybe Trie) }

emptyTrie :: Trie
emptyTrie = Trie { passing: 0, children: Array.replicate 26 Nothing }

insertWord :: String -> Trie -> Trie
insertWord word (Trie node) = case uncons word of
  Nothing -> Trie node
  Just { head: letter, tail: rest } -> Trie node { children = fromMaybe node.children (Array.modifyAt (slotOf letter) (Just <<< insertWord rest <<< passedThrough) node.children) }
  where
  passedThrough existing = do
    let Trie child = fromMaybe emptyTrie existing
    Trie child { passing = child.passing + 1 }

scoreAlong :: String -> Trie -> Int
scoreAlong word (Trie { children }) = case uncons word of
  Nothing -> 0
  Just { head: letter, tail: rest } -> case join (Array.index children (slotOf letter)) of
    Nothing -> 0
    Just child@(Trie { passing }) -> passing + scoreAlong rest child

slotOf :: Char -> Int
slotOf letter = toCharCode letter - toCharCode 'a'

main :: Effect Unit
main = do
  log "-- two words added to one trie each make a version of their own"
  let base = insertWord "ab" emptyTrie
  let left = insertWord "abc" base
  let right = insertWord "abd" base
  log (show [ scoreAlong "abc" base, scoreAlong "abd" base, scoreAlong "abc" left, scoreAlong "abd" left, scoreAlong "abc" right, scoreAlong "abd" right ])
  log "-- the trie they share still holds one word"
  log (show (scoreAlong "ab" base))
  log "-- a trie folded over twice from one start"
  let start = foldl (flip insertWord) emptyTrie [ "x" ]
  let once = foldl (flip insertWord) start [ "xy" ]
  let twice = foldl (flip insertWord) start [ "xz", "xz" ]
  log (show [ scoreAlong "xy" start, scoreAlong "xy" once, scoreAlong "xz" once, scoreAlong "xz" twice ])
