module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

data Color = Red | Black

data Tree = Leaf | Node Color Tree Int Tree

-- Okasaki's balance, but its second rotation keeps the wrong node on top.
lopsided :: Color -> Tree -> Int -> Tree -> Tree
lopsided Black (Node Red (Node Red a x b) y c) z d = Node Red (Node Black a x b) y (Node Black c z d)
lopsided Black (Node Red a x (Node Red b y c)) z d = Node Red (Node Black a x b) z (Node Black c y d)
lopsided Black a x (Node Red (Node Red b y c) z d) = Node Red (Node Black a x b) y (Node Black c z d)
lopsided Black a x (Node Red b y (Node Red c z d)) = Node Red (Node Black a x b) y (Node Black c z d)
lopsided color a x b = Node color a x b

insLopsided :: Int -> Tree -> Tree
insLopsided x Leaf = Node Red Leaf x Leaf
insLopsided x (Node color a y b)
  | x < y = lopsided color (insLopsided x a) y b
  | x > y = lopsided color a y (insLopsided x b)
  | otherwise = Node color a y b

balance :: Color -> Tree -> Int -> Tree -> Tree
balance Black (Node Red (Node Red a x b) y c) z d = Node Red (Node Black a x b) y (Node Black c z d)
balance Black (Node Red a x (Node Red b y c)) z d = Node Red (Node Black a x b) y (Node Black c z d)
balance Black a x (Node Red (Node Red b y c) z d) = Node Red (Node Black a x b) y (Node Black c z d)
balance Black a x (Node Red b y (Node Red c z d)) = Node Red (Node Black a x b) y (Node Black c z d)
balance color a x b = Node color a x b

ins :: Int -> Tree -> Tree
ins x Leaf = Node Red Leaf x Leaf
ins x (Node color a y b)
  | x < y = balance color (ins x a) y b
  | x > y = balance color a y (ins x b)
  | otherwise = Node color a y b

blacken :: Tree -> Tree
blacken (Node _ a y b) = Node Black a y b
blacken Leaf = Leaf

lopsidedFrom :: Int -> Tree -> Tree
lopsidedFrom 0 acc = acc
lopsidedFrom n acc = lopsidedFrom (n - 1) (blacken (insLopsided ((n * 37) `mod` 101) acc))

-- Okasaki's insertion, but from a tree with a red node under a red one, or keyed by the tree.
upFrom :: Int -> Int -> Tree -> Tree
upFrom n limit acc = if n > limit then acc else upFrom (n + 1) limit (blacken (ins n acc))

-- Okasaki's insertion from empty, but part way through it goes on from a tree that breaks the rule.
resumed :: Int -> Tree -> Tree
resumed n acc
  | n == 0 = acc
  | n == 5 = resumed 4 (Node Red (Node Red Leaf 100 Leaf) 101 Leaf)
  | otherwise = resumed (n - 1) (blacken (ins n acc))

sizedFrom :: Int -> Tree -> Tree
sizedFrom 0 acc = acc
sizedFrom n acc = sizedFrom (n - 1) (blacken (ins (n * 10 + size acc) acc))

size :: Tree -> Int
size Leaf = 0
size (Node _ a _ b) = size a + 1 + size b

shown :: Tree -> String
shown Leaf = "."
shown (Node c a x b) = "(" <> shown a <> show x <> (case c of
  Red -> "r"
  Black -> "b") <> shown b <> ")"

main :: Effect Unit
main = do
  log (shown (lopsidedFrom 12 Leaf))
  let reds = Node Red (Node Red Leaf 1 Leaf) 2 Leaf
  log (shown (upFrom 3 9 reds))
  log (shown (upFrom 3 9 Leaf))
  log (shown (sizedFrom 6 Leaf))
  log (shown (resumed 8 Leaf))
  log (spelled (wordsFrom [ "ﬀ", "𝒜", "b", "a", "ﬀa" ] 0 None))

-- Okasaki's tree of Strings, which Go's `<` would order by bytes rather than code units.
data Words = None | Some Color Words String Words

balanceWords :: Color -> Words -> String -> Words -> Words
balanceWords Black (Some Red (Some Red a x b) y c) z d = Some Red (Some Black a x b) y (Some Black c z d)
balanceWords Black (Some Red a x (Some Red b y c)) z d = Some Red (Some Black a x b) y (Some Black c z d)
balanceWords Black a x (Some Red (Some Red b y c) z d) = Some Red (Some Black a x b) y (Some Black c z d)
balanceWords Black a x (Some Red b y (Some Red c z d)) = Some Red (Some Black a x b) y (Some Black c z d)
balanceWords color a x b = Some color a x b

insWord :: String -> Words -> Words
insWord x None = Some Red None x None
insWord x (Some color a y b)
  | x < y = balanceWords color (insWord x a) y b
  | x > y = balanceWords color a y (insWord x b)
  | otherwise = Some color a y b

addWord :: String -> Words -> Words
addWord x t = case insWord x t of
  Some _ a y b -> Some Black a y b
  None -> None

wordsFrom :: Array String -> Int -> Words -> Words
wordsFrom words at acc = case Array.index words at of
  Just word -> wordsFrom words (at + 1) (addWord word acc)
  Nothing -> acc

spelled :: Words -> String
spelled None = "."
spelled (Some _ a x b) = "(" <> spelled a <> x <> spelled b <> ")"
