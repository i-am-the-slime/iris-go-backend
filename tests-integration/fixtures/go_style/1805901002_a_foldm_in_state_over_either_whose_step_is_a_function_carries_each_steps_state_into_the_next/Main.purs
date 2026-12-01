module Main where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Monad.State (StateT, evalStateT, get, modify_)
import Data.Array as Array
import Data.Either (Either)
import Data.Foldable (foldM, traverse_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)

type Validate = StateT (Set Int) (Either String)

data Binder = Var String (Maybe Int) | Constructor (Array Binder) | Wild

register :: Map String (Maybe Int) -> String -> Maybe Int -> Validate (Map String (Maybe Int))
register scope name identity = do
  traverse_ (\key -> do
    seen <- get
    when (Set.member key seen) $ throwError "duplicate"
    modify_ (Set.insert key)) identity
  pure $ Map.insert name identity scope

binder :: Map String (Maybe Int) -> Binder -> Validate (Map String (Maybe Int))
binder scope = case _ of
  Wild -> pure unit $> scope
  Var name identity -> register scope name identity
  Constructor patterns -> foldM binder scope patterns

program :: Array Binder -> Validate (Array String)
program patterns = do
  scope <- foldM binder Map.empty patterns
  pure (Array.fromFoldable (Map.keys scope))

main :: Effect Unit
main = do
  log (show (evalStateT (program [ Var "a" (Just 0), Constructor [ Var "b" (Just 1), Wild, Constructor [ Var "c" Nothing ] ] ]) Set.empty))
  log (show (evalStateT (program [ Var "a" (Just 0), Constructor [ Var "b" (Just 0) ] ]) Set.empty))
