module Main where

import Prelude

import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console (log)

data Expr
  = Val Int
  | Add Expr Expr
  | Mul Expr Expr
  | Sub Expr Expr

eval :: Expr -> Int
eval (Val n) = n
eval (Add a b) = eval a + eval b
eval (Mul a b) = eval a * eval b
eval (Sub a b) = eval a - eval b

size :: Expr -> Int
size (Val _) = 1
size (Add a b) = 1 + size a + size b
size (Mul a b) = 1 + size a + size b
size (Sub a b) = 1 + size a + size b

buildTree :: Int -> Expr
buildTree 0 = Val 1
buildTree n = Add (Mul (Val n) (buildTree (n - 1))) (Sub (buildTree (n - 1)) (Val 1))

ladder :: Int -> Int -> Expr
ladder step n
  | n <= 0 = Val step
  | otherwise =
      let
        next = n - 1
      in
        if n > 20 then Mul (ladder step next) (Val 2) else Sub (ladder (step + 1) next) (Val next)

main :: Effect Unit
main = do
  for_ [ 0, 3, 8 ] \depth -> do
    log (show (eval (buildTree depth)))
  for_ [ 2, 10 ] \depth -> do
    log (show (size (buildTree depth)))
  for_ [ 25, 100 ] \steps -> do
    log (show (eval (ladder 1 steps)))
    log (show (size (ladder 2 steps)))
  for_ [ 4 ] \depth -> do
    let kept = buildTree depth
    log (show (eval kept + size kept))
