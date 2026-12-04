module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Effect (Effect)
import Effect.Console (log)
import Unsafe.Coerce (unsafeCoerce)

-- | Storage that forgets the type of what it holds, as Control.Monad.Free's does.
data Val

forget :: forall a. a -> Val
forget = unsafeCoerce

recall :: forall a. Val -> a
recall = unsafeCoerce

-- | A monoidal fold whose running total lives in erased storage between steps.
foldThroughStorage :: forall a m. Monoid m => (a -> m) -> Array a -> m
foldThroughStorage visit = recall <<< Array.foldl step (forget (mempty :: m))
  where
  step total node = forget (recall total <> visit node)

newtype Warning = Warning { rule :: String, line :: Int, fix :: Maybe String }

type Depth = { name :: String, depth :: Int }

warningsAt :: Int -> Array Warning
warningsAt line
  | line `mod` 3 == 0 = [ Warning { rule: "three", line, fix: Just "drop it" } ]
  | line `mod` 5 == 0 = [ Warning { rule: "five", line, fix: Nothing }, Warning { rule: "again", line, fix: Nothing } ]
  | otherwise = []

namesAt :: Int -> Array String
namesAt line = if line `mod` 4 == 0 then [ "n" <> show line ] else []

depthsAt :: Int -> Array Depth
depthsAt line = Array.replicate (line `mod` 3) { name: "d" <> show line, depth: line }

-- | The same array read back at an erased element type, as a generic reader would.
optionalAt :: Int -> Array (Maybe Int)
optionalAt line = [ if line `mod` 2 == 0 then Just line else Nothing ]

readBackLoosely :: Array (Maybe Int) -> Array (Maybe Val)
readBackLoosely = recall <<< forget

showWarning :: Warning -> String
showWarning (Warning w) = w.rule <> "@" <> show w.line <> fromMaybe "" (map (" fix: " <> _) w.fix)

main :: Effect Unit
main = do
  let lines = Array.range 1 16
  for_ (foldThroughStorage warningsAt lines) (log <<< showWarning)
  log (joinWith "," (foldThroughStorage namesAt lines))
  log (joinWith "," (foldThroughStorage depthsAt lines <#> \d -> d.name <> ":" <> show d.depth))
  let loose = readBackLoosely (foldThroughStorage optionalAt lines)
  log (joinWith "," (loose <#> maybe' (\value -> show (recall value :: Int))))
  where
  maybe' f = case _ of
    Just value -> f value
    Nothing -> "-"
