module Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Maybe (fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let xs = [1, 2, 3, 4, 5]
  let ys = [10, 20, 30]
  let Tuple lefts rights = Array.unzip (Array.zip xs ys)
  let updated = fromMaybe [] (Array.updateAt 0 99 lefts)
  let poked = ST.run do
        array <- STArray.unsafeThaw lefts
        _ <- STArray.poke 1 77 array
        _ <- STArray.push 66 array
        STArray.unsafeFreeze array
  log (show updated <> " " <> show poked <> " " <> show (Array.snoc rights 40))
  log (show lefts <> " " <> show rights <> " " <> show xs <> " " <> show ys)
