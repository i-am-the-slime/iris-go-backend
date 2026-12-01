module Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Console (log)

type Small = { a :: Int, b :: Int }

type Wide = { label :: String, count :: Int, total :: Int, last :: Int, scale :: Number }

bumpB :: Int -> Small -> Small
bumpB 0 r = r
bumpB n r = bumpB (n - 1) (r { b = r.b + 1 })

stepWide :: Int -> Int -> Wide -> Wide
stepWide i limit r
  | i >= limit = r
  | otherwise = stepWide (i + 1) limit (r { count = r.count + 1, total = r.total - 3, last = i })

countDown :: Int -> String
countDown n
  | n <= 0 = "done"
  | otherwise = countDown (n - 1)

sumSmall :: Small -> Int
sumSmall r = r.a + r.b

main :: Effect Unit
main = do
  let counts = Array.range (-5) 30
  let naturals = Array.filter (_ >= 0) counts
  log (show (naturals <#> \n -> sumSmall (bumpB n { a: n, b: 2 })))
  log (show (counts <#> \n -> stepWide 0 n { label: "w", count: 1, total: 100, last: -1, scale: 0.5 }))
  log (show (counts <#> countDown))
