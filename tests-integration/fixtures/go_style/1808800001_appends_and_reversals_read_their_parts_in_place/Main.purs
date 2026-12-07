module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr, sum)
import Data.List (List(..), (:))
import Data.List as List
import Effect (Effect)
import Effect.Console (log)

type Stack = { items :: List Int, size :: Int }

push :: Int -> Stack -> Stack
push x stack = { items: x : stack.items, size: stack.size + 1 }

oldestFirst :: Stack -> Array Int
oldestFirst stack = Array.fromFoldable (List.reverse stack.items)

appended :: Array Int -> Array Int -> Array (Array Int)
appended xs ys =
  [ xs <> map (_ * 2) ys
  , map (_ * 2) xs <> ys
  , xs <> (ys # Array.filter (_ > 2) <#> (_ + 1))
  , Array.filter (_ < 3) xs <> (ys <#> negate) <> [ 99 ]
  , Array.snoc (xs <#> (_ * 3)) 7
  , Array.cons 0 (map (_ * 3) xs)
  , Array.concat [ map (_ * 5) xs, ys, Array.filter (_ > 1) ys, [] ]
  , (xs <#> (_ - 1)) <> [ 42 ] <> (ys <#> (_ + 1))
  , [ 1, 2 ] <> Array.filter (_ > 3) xs
  , foldl (\acc x -> acc <> map (_ * x) ys) [] xs
  , xs <> Array.range 10 12 <> Array.reverse ys
  , Array.concatMap (\x -> [ x, x ]) xs <> ys
  ]

reversed :: Array Int -> Array (Array Int)
reversed xs =
  [ map (_ * 2) (Array.reverse xs)
  , [ foldl (\a x -> a * 10 + x) 0 (Array.reverse xs)
    , foldr (\x a -> a * 10 + x) 0 (Array.reverse (xs <#> (_ + 1)))
    , sum (Array.reverse xs)
    , Array.length (Array.reverse (map (_ + 1) xs))
    ]
  , Array.filter (_ > 2) (Array.reverse xs)
  , map (_ * 3) (Array.reverse (Array.range 1 (Array.length xs)))
  , map (_ * 3) (Array.reverse (Array.range (Array.length xs) 1))
  , Array.mapWithIndex (\i x -> i * 100 + x) (Array.reverse xs)
  , Array.concatMap (\x -> [ x, -x ]) (Array.reverse xs)
  , Array.reverse (Array.reverse xs) <#> (_ + 1)
  , map (_ + 1) (Array.reverse (map (_ * 10) xs))
  , Array.zipWith (+) (Array.reverse xs) xs
  , [ if Array.any (_ > 3) (Array.reverse xs) then 1 else 0 ]
  ]

main :: Effect Unit
main = do
  let xs = Array.range 1 5
  let ys = [ 7, 1, 8, 2 ]
  let empty = [] :: Array Int
  log (show (appended xs ys))
  log (show (appended empty ys))
  log (show (appended xs empty))
  log (show (reversed xs))
  log (show (reversed empty))
  log (show (Array.reverse xs <#> show))
  let stacks = (xs <> empty) <#> \n -> foldl (flip push) { items: Nil, size: 0 } (Array.range 1 n)
  log (show (map oldestFirst stacks))
  log (show (oldestFirst { items: Nil, size: 0 }))
