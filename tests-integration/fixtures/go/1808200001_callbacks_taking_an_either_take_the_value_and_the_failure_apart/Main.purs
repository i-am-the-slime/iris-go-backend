module Main where

import Prelude

import Data.Either (Either(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, forkAff, joinFiber, launchAff_, makeAff, nonCanceler, runAff_)
import Effect.Class (liftEffect)
import Effect.Exception (error, message)
import Effect.Ref as Ref

settled :: Int -> Aff Int
settled n = makeAff \k -> do
  if n > 2 then k (Left (error ("too many: " <> show n))) else k (Right (n * 10))
  pure nonCanceler

main :: Effect String
main = do
  seen <- Ref.new ""
  let note line = Ref.modify_ (_ <> line <> ";") seen
  launchAff_ do
    a <- settled 1
    fiber <- forkAff (settled 2)
    b <- joinFiber fiber
    failed <- attempt (settled 3)
    liftEffect case failed of
      Left e -> note (show (a + b) <> " then " <> message e)
      Right n -> note (show n)
  runAff_ (\result -> note (either' result)) (settled 4)
  Ref.read seen
  where
  either' = case _ of
    Left e -> "failed: " <> message e
    Right n -> "got " <> show n
