module Main where

import Prelude

import Data.Char (toCharCode)
import Data.FastVect.FastVect (Vect, indexModulo, modify, replicate)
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

prefixScores :: Array String -> Array Int
prefixScores words = words <#> \word -> scoreAlong word trie
  where
  trie = foldl (flip insertWord) emptyTrie words

main :: Effect Unit
main = do
  log "-- each word scores the words that share each of its prefixes"
  log (show (prefixScores [ "abc", "ab", "bc", "b" ]))
  log (show (prefixScores [ "abcd" ]))
  log "-- letters without a slot of their own are left out"
  log (show (prefixScores [ "axb", "ab" ]))
