module Main where

import Prelude

import Data.Array as Array
import Data.Array as A

numbers :: Array Int
numbers = Array.range 1 5

-- Every part's length is known: one allocation, the array copied and the
-- mapped elements written at their positions behind it.
appendMapped :: Array Int -> Array Int -> Array Int
appendMapped xs ys = xs <> map (_ * 2) ys

mappedThenAppended :: Array Int -> Array Int -> Array String
mappedThenAppended xs ys = (xs <#> show <#> (_ <> "!")) <> (ys <#> show)

-- A filter's length is not known: the parts are appended into room for the
-- others.
appendFiltered :: Array Int -> Array Int -> Array Int
appendFiltered xs ys = xs <> (ys # Array.filter (_ > 2) <#> (_ + 1))

snocMapped :: Array Int -> Array Int
snocMapped xs = Array.snoc (xs <#> (_ * 3)) 7

consMapped :: Array Int -> Array Int
consMapped xs = Array.cons 0 (map (_ * 3) xs)

concatenated :: Array Int -> Array Int -> Array Int
concatenated xs ys = Array.concat [ map (_ * 5) xs, ys, Array.filter (_ > 1) ys ]

aroundALiteral :: Array Int -> Array Int
aroundALiteral xs = (xs <#> (_ - 1)) <> [ 42 ] <> (xs <#> (_ + 1))

nestedArrays :: Array Int -> Array (Array Int)
nestedArrays xs = Array.snoc (xs <#> \x -> [ x, x ]) [ 0 ]

-- A pipeline counting the positions of its own array appends, as its length
-- is not known.
countingItsOwnPositions :: Array (Array Int) -> Array Int
countingItsOwnPositions xss = [ 0 ] <> A.concatMap (\r -> [ r.i, r.x ]) (A.mapWithIndex (\i x -> { i, x }) (A.concatMap identity xss))

main :: { ints :: Array (Array Int), strings :: Array (Array String), nested :: Array (Array Int) }
main =
  { ints:
      [ appendMapped numbers numbers
      , appendFiltered numbers numbers
      , snocMapped numbers
      , consMapped numbers
      , concatenated numbers numbers
      , aroundALiteral numbers
      , countingItsOwnPositions [ numbers, numbers ]
      ]
  , strings: [ mappedThenAppended numbers numbers ]
  , nested: nestedArrays numbers
  }
