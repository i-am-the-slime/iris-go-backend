module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec, tailRecM)
import Data.Array as Array
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log, logShow)

type Squares = { left :: Int, found :: Array Int }

main :: Effect Unit
main = do
  let base = { left: 4, found: [ 1, 2 ] }
  logShow (tailRec squares base)
  logShow (tailRec squares base { left = 2 })
  logShow base.found
  counted <- tailRecM counting { left: 5, found: Array.replicate 5 0 }
  logShow counted
  again <- tailRecM counting base
  logShow again
  logShow base.found

squares :: Squares -> Step Squares (Array Int)
squares state
  | state.left <= 0 = Done state.found
  | otherwise = Loop state { left = state.left - 1, found = Array.snoc state.found (state.left * state.left) }

counting :: Squares -> Effect (Step Squares (Array Int))
counting state
  | state.left <= 0 = pure (Done state.found)
  | otherwise = do
      log ("left " <> show state.left)
      let slot = state.left `mod` Array.length state.found
      pure (Loop state { left = state.left - 1, found = fromMaybe state.found (Array.modifyAt slot (_ + state.left) state.found) })
