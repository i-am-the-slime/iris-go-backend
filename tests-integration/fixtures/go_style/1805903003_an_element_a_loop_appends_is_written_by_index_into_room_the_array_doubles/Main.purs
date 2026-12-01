module Main where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.Rec.Class (Step(..), tailRecM)
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (sum)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

pushed :: Int -> Array Int
pushed n = ST.run do
  array <- STArray.new
  pushFrom 1 n array
  STArray.unsafeFreeze array

pushFrom :: forall r. Int -> Int -> STArray r Int -> ST r Unit
pushFrom start n array = tailRecM step start
  where
  step i
    | i > n = pure (Done unit)
    | otherwise = do
        _ <- STArray.push (i * i) array
        pure (Loop (i + 1))

pushedOnto :: Array Int -> Array Int
pushedOnto start = ST.run do
  array <- STArray.thaw start
  pushFrom 1 3 array
  STArray.unsafeFreeze array

main :: Effect Unit
main = do
  log (show (pushed 5))
  log (show (pushed 0))
  let many = pushed 3000000
  log (show (Array.length many) <> " " <> show (Array.last many) <> " " <> show (sum (Array.take 100 many)))
  let start = [7, 8]
  log (show (pushedOnto start) <> " " <> show start)
  let evens = Array.filter (\x -> x `mod` 2 == 0) (Array.range 1 100001)
  log (show (Array.length evens) <> " " <> show (Array.head evens) <> " " <> show (Array.last evens))
  let kept = Array.mapMaybe (\x -> if x `mod` 3 == 0 then Just (x * 10) else Nothing) (Array.range 1 20)
  log (show kept)
  log (show (Array.length (Array.filter (_ > 5) [1, 2, 3])) <> " " <> show (Array.filter (const true) [Just 1, Nothing]))
