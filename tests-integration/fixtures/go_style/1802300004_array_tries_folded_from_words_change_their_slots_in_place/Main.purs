module Main where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl, foldr)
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

prefixScores :: Array String -> Array Int
prefixScores words = words <#> \word -> scoreAlong word trie
  where
  trie = foldl (flip insertWord) emptyTrie words

main :: Effect Unit
main = do
  log "-- each word scores the words that share each of its prefixes"
  log (show (prefixScores [ "abc", "ab", "bc", "b" ]))
  log "-- empty words pass through no letter"
  log (show (prefixScores [ "", "a", "", "ab" ]))
  log "-- words that share a long prefix"
  log (show (prefixScores [ "banana", "band", "bandana", "ban", "b" ]))
  log "-- a trie folded from the right, read for words it holds and words it lacks"
  let trie = foldr insertWord emptyTrie [ "tea", "ten", "to", "inn" ]
  log (show ([ "tea", "te", "t", "in", "x", "" ] <#> \word -> scoreAlong word trie))
