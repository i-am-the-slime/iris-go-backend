module Main where

import Prelude

import Data.Array as Array
import Data.Int32 (Int32, fromInt, toInt)

-- | Int32s are four bytes, so both sit in one word after the slice: 32 bytes, not 40.
type Link = { from :: Int32, members :: Array String, to :: Int32 }

-- | Ints take eight bytes and Chars four, so the Ints come first: 24 bytes, not 32.
type Mixed = { a :: Char, b :: Int, c :: Char, d :: Int }

-- | A narrowed Int moves behind the Number it would otherwise leave padding before.
data Chain = Step Int Number Boolean Chain | End

link :: Int -> Link
link n = { from: fromInt n, members: [ show n ], to: fromInt (n + 1) }

mixed :: Int -> Mixed
mixed n = { a: 'x', b: n, c: 'y', d: n * 2 }

chain :: Int -> Chain
chain = go End
  where
  go built n
    | n <= 0 = built
    | otherwise = go (Step n (0.5 * toNumber n) (n > 3) built) (n - 1)
  toNumber n = if n > 50 then 2.0 else 1.0

walked :: Chain -> Number
walked = case _ of
  Step count weight seen rest -> (if seen then weight else 0.0) + walked rest + (if count > 90 then 1.0 else 0.0)
  End -> 0.0

main :: Array String
main =
  [ show (Array.range 1 3 <#> link <#> \l -> toInt l.from + toInt l.to + Array.length l.members)
  , show (Array.range 1 3 <#> mixed <#> \m -> show m.a <> show m.b <> show m.c <> show m.d)
  , show (walked (chain 100))
  ]
