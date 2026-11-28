module Main where

import Prelude

import Data.Foldable (foldr)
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

prefixScores :: Array String -> Array Int
prefixScores words = words <#> \word -> scoreAlong word trie
  where
  trie = foldr insertWord emptyTrie words

main :: Effect Unit
main = do
  log "-- each word scores the words that share each of its prefixes"
  log (show (prefixScores [ "abc", "ab", "bc", "b" ]))
  log "-- empty words pass through no letter"
  log (show (prefixScores [ "", "a", "", "ab" ]))
  log "-- words with letters past ASCII share their prefixes too"
  log (show (prefixScores [ "café", "cafés", "caf", "ça", "ç", "😀a", "😀b", "🚀" ]))
  log "-- a trie read for words it holds and words it lacks"
  let trie = foldr insertWord emptyTrie [ "tea", "té", "to", "😀" ]
  log (show ([ "tea", "té", "t", "😀", "😁", "x", "" ] <#> \word -> scoreAlong word trie))
