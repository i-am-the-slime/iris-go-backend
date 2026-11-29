module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (logShow)

type Counting = { left :: Int, squares :: Map Int Int }

main :: Effect Unit
main = do
  let seed = { left: 6, squares: Map.fromFoldable [ 100 /\ 1 ] }
  let counted = tailRec count seed
  let countedAgain = tailRec count seed { left = 3 }
  logShow (Map.toUnfoldable counted :: Array (Int /\ Int))
  logShow (Map.toUnfoldable countedAgain :: Array (Int /\ Int))
  logShow (Map.toUnfoldable seed.squares :: Array (Int /\ Int))
  logShow (Map.findMin (tailRec ordered seed))

count :: Counting -> Step Counting (Map Int Int)
count state
  | state.left == 0 = Done state.squares
  | otherwise = Loop state { left = state.left - 1, squares = Map.insert state.left (state.left * state.left) state.squares }

-- | Asks the map it builds for its least key before every write.
ordered :: Counting -> Step Counting (Map Int Int)
ordered state = case Map.findMin state.squares of
  Just least | state.left > 0 -> Loop state { left = state.left - 1, squares = Map.insert (least.key - state.left) state.left state.squares }
  _ -> Done state.squares
