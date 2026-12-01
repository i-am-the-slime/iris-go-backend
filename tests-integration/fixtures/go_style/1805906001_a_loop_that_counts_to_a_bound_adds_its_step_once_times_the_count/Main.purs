module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Foldable (sum)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

addTimes :: Int -> Int -> Int -> Int
addTimes 0 step total = total
addTimes n step total = addTimes (n - 1) step (total + step)

subtractTimes :: Int -> Int -> Int
subtractTimes n total
  | n <= 0 = total
  | otherwise = subtractTimes (n - 1) (total - 7)

countUpTo :: Int -> Int -> Int -> Int
countUpTo bound i total
  | i > bound = total + i
  | otherwise = countUpTo bound (i + 1) (total + 3)

lastWritten :: Int -> Int -> Int -> Int
lastWritten bound i last
  | i >= bound = last * 1000 + i
  | otherwise = lastWritten bound (i + 1) (i * 2)

modifiedTimes :: Int -> Effect Int
modifiedTimes count = do
  ref <- Ref.new 5
  tailRecM
    ( \remaining ->
        if remaining <= 0 then pure (Done unit)
        else do
          _ <- Ref.modify (_ + 2) ref
          pure (Loop (remaining - 1))
    )
    count
  Ref.read ref

writtenUpTo :: Int -> Int
writtenUpTo n = ST.run do
  ref <- STRef.new (-1)
  tailRecM
    ( \i ->
        if i > n then pure (Done unit)
        else do
          _ <- STRef.write i ref
          pure (Loop (i + 1))
    )
    1
  STRef.read ref

main :: Effect Unit
main = do
  let counts = Array.range (-40) 40
  let naturals = Array.filter (_ >= 0) counts
  log (show (naturals <#> \n -> addTimes n (n - 3) 11))
  log (show (counts <#> \n -> subtractTimes n n))
  log (show (counts <#> \n -> countUpTo n (-2) 0))
  log (show (counts <#> \n -> lastWritten n 0 (-9)))
  modified <- Array.foldM (\total n -> (_ + total) <$> modifiedTimes n) 0 counts
  log (show modified)
  log (show (sum (counts <#> writtenUpTo)))
