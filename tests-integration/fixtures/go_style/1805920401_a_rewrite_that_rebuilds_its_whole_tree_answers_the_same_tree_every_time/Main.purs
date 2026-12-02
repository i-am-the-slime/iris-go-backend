module Main where

import Prelude

import Data.Array ((..))
import Data.Foldable (all, foldl)
import Effect (Effect)
import Effect.Console (log)

data Expr = Lit Int | Var Int | Neg Expr | Add Expr Expr | Mul Expr Expr

main :: Effect Unit
main = do
  let trees = (1 .. 40) <#> \seed -> build (seed * 3) seed
  log (render (simplify (build 12 5)))
  log (show (all (\tree -> evaluate (simplify tree) == evaluate tree) trees))
  log (show (all (\tree -> render (simplify tree) == render (simplify tree)) trees))
  log (show (foldl (\total tree -> total + size (simplify tree)) 0 trees))
  log (render (keepRight (build 9 2)))

build :: Int -> Int -> Expr
build n seed
  | n <= 1 = if seed `mod` 3 == 0 then Var (seed `mod` 5) else Lit (seed `mod` 4)
  | seed `mod` 3 == 0 = Neg (build (n - 1) ((seed * 7 + 1) `mod` 1009))
  | seed `mod` 3 == 1 = Add (build (n / 2) ((seed * 3 + 2) `mod` 1009)) (build (n - n / 2) ((seed * 5 + 1) `mod` 1009))
  | otherwise = Mul (build (n / 2) ((seed * 11 + 3) `mod` 1009)) (build (n - n / 2) ((seed + 7) `mod` 1009))

simplify :: Expr -> Expr
simplify = case _ of
  Lit n -> Lit n
  Var v -> Var v
  Neg e -> case simplify e of
    Neg inner -> inner
    Lit n -> Lit (negate n)
    other -> Neg other
  Add l r -> case simplify l, simplify r of
    Lit a, Lit b -> Lit (a + b)
    Lit 0, e -> e
    e, Lit 0 -> e
    l', r' -> Add l' r'
  Mul l r -> case simplify l, simplify r of
    Lit 0, _ -> Lit 0
    _, Lit 0 -> Lit 0
    Lit a, Lit b -> Lit (((a `mod` 101) * (b `mod` 101)) `mod` 10007)
    l', r' -> Mul l' r'

keepRight :: Expr -> Expr
keepRight = case _ of
  Add l r -> Add (keepRight l) r
  Mul l r -> Mul l (keepRight r)
  Neg e -> Neg (keepRight e)
  e -> e

evaluate :: Expr -> Int
evaluate = case _ of
  Lit n -> n
  Var v -> v * 2 - 3
  Neg e -> negate (evaluate e)
  Add l r -> evaluate l + evaluate r
  Mul l r -> ((evaluate l `mod` 101) * (evaluate r `mod` 101)) `mod` 10007

size :: Expr -> Int
size = case _ of
  Neg e -> 1 + size e
  Add l r -> 1 + size l + size r
  Mul l r -> 1 + size l + size r
  _ -> 1

render :: Expr -> String
render = case _ of
  Lit n -> show n
  Var v -> "x" <> show v
  Neg e -> "-(" <> render e <> ")"
  Add l r -> "(" <> render l <> " + " <> render r <> ")"
  Mul l r -> "(" <> render l <> " * " <> render r <> ")"
