module Main where

import Prelude

import Data.Char (toCharCode)
import Data.FastVect.FastVect (Vect, indexModulo, modify, replicate, set, toArray)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (uncons)
import Effect (Effect)
import Effect.Console (log)
import Type.Proxy (Proxy(..))

newtype Trie = Trie { passing :: Int, children :: Vect 26 (Maybe Trie) }

emptyTrie :: Trie
emptyTrie = Trie { passing: 0, children: replicate (Proxy @26) Nothing }

insertWord :: String -> Trie -> Trie
insertWord word (Trie node) = case uncons word of
  Nothing -> Trie node
  Just { head: letter, tail: rest } -> Trie node { children = modifyChild letter (Just <<< insertWord rest <<< passedThrough) node.children }
  where
  passedThrough existing = do
    let Trie child = fromMaybe emptyTrie existing
    Trie child { passing = child.passing + 1 }

modifyChild :: Char -> (Maybe Trie -> Maybe Trie) -> Vect 26 (Maybe Trie) -> Vect 26 (Maybe Trie)
modifyChild letter change children = case letter of
  'a' -> modify (Proxy @0) change children
  'b' -> modify (Proxy @1) change children
  'c' -> modify (Proxy @2) change children
  'd' -> modify (Proxy @3) change children
  _ -> children

scoreAlong :: String -> Trie -> Int
scoreAlong word (Trie { children }) = case uncons word of
  Nothing -> 0
  Just { head: letter, tail: rest } -> case indexModulo (toCharCode letter - toCharCode 'a') children of
    Nothing -> 0
    Just child@(Trie { passing }) -> passing + scoreAlong rest child

main :: Effect Unit
main = do
  log "-- two slots set in one vector each make a version of their own"
  let base = replicate (Proxy @3) 0 :: Vect 3 Int
  let left = set (Proxy @0) 1 base
  let right = set (Proxy @0) 2 base
  log (show (toArray <$> [ base, left, right ]))
  log "-- a vector folded over from a start keeps the start as it was"
  let start = modify (Proxy @1) (_ + 1) base
  let counted = foldl (\counts _ -> modify (Proxy @1) (_ + 1) counts) start [ 1, 2 ]
  log (show (toArray <$> [ start, counted ]))
  log "-- two words added to one trie each make a version of their own"
  let shared = insertWord "ab" emptyTrie
  let withC = insertWord "abc" shared
  let withD = insertWord "abd" shared
  log (show [ scoreAlong "abc" shared, scoreAlong "abd" shared, scoreAlong "abc" withC, scoreAlong "abd" withC, scoreAlong "abc" withD, scoreAlong "abd" withD ])
  log (show (scoreAlong "ab" shared))
  log "-- a trie folded over twice from one start"
  let first = foldl (flip insertWord) emptyTrie [ "a" ]
  let once = foldl (flip insertWord) first [ "ab" ]
  let twice = foldl (flip insertWord) first [ "ac", "ac" ]
  log (show [ scoreAlong "ab" first, scoreAlong "ab" once, scoreAlong "ac" once, scoreAlong "ac" twice ])
