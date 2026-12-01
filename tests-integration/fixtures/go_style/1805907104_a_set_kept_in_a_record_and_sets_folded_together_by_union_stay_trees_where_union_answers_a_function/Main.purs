module Main where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Shapes.Vars (Shape(..), variables)

-- The constrained variables, kept as a tree in a record field that a renderer handed on as a
-- value reads.
type Context = { colours :: Map String String, constrainedVars :: Set String }

constrainedNames :: Array { args :: Array Shape } -> Set String
constrainedNames = Array.foldl (\acc c -> Array.foldl (\names arg -> Set.union names (variables arg)) acc c.args) Set.empty

coloured :: Array String -> Map String String
coloured names = Map.fromFoldable (Array.mapWithIndex (\i name -> Tuple name ("c" <> show i)) (Array.nub names))

rendered :: Context -> Shape -> String
rendered ctx = case _ of
  Var name
    | Set.member name ctx.constrainedVars -> "[" <> name <> "]"
    | otherwise -> name <> ":" <> fromMaybe "?" (Map.lookup name ctx.colours)
  Con name -> name
  App head args -> rendered ctx head <> "(" <> Array.intercalate "," (args <#> rendered ctx) <> ")"
  Arrow from to -> rendered ctx from <> " -> " <> rendered ctx to
  Constrained cs body -> renderedWith rendered (ctx { constrainedVars = constrainedNames cs }) body
  Record fields _ -> "{" <> Array.intercalate "," (map (\field -> rendered ctx field.value) fields) <> "}"

renderedWith :: (Context -> Shape -> String) -> Context -> Shape -> String
renderedWith render ctx shape = "<" <> render ctx shape <> ">"

render :: Shape -> String
render shape = rendered { colours: coloured (Set.toUnfoldable (variables shape)), constrainedVars: Set.empty } shape

main :: Effect Unit
main = do
  log (render (Constrained [ { args: [ Var "a" ] } ] (Arrow (Var "a") (App (Con "Maybe") [ Var "b", Record [ { value: Var "c" } ] (Just "r") ]))))
  log (render (Arrow (Var "x") (Var "y")))
