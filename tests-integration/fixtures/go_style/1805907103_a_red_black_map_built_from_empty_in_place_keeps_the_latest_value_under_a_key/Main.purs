module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

data Colour = B | R

-- The colour last and the value before the key: any field order will do.
data Map = Tip | Bin Map String Int Map Colour

balance :: Map -> String -> Int -> Map -> Colour -> Map
balance (Bin (Bin a xv x b R) yv y c R) zv z d B = Bin (Bin a xv x b B) yv y (Bin c zv z d B) R
balance (Bin a xv x (Bin b yv y c R) R) zv z d B = Bin (Bin a xv x b B) yv y (Bin c zv z d B) R
balance a xv x (Bin (Bin b yv y c R) zv z d R) B = Bin (Bin a xv x b B) yv y (Bin c zv z d B) R
balance a xv x (Bin b yv y (Bin c zv z d R) R) B = Bin (Bin a xv x b B) yv y (Bin c zv z d B) R
balance a v k b colour = Bin a v k b colour

put :: String -> Int -> Map -> Map
put value key Tip = Bin Tip value key Tip R
put value key (Bin a v k b colour) = case compare key k of
  LT -> balance (put value key a) v k b colour
  GT -> balance a v k (put value key b) colour
  EQ -> Bin a value k b colour

store :: String -> Int -> Map -> Map
store value key m = case put value key m of
  Bin a v k b _ -> Bin a v k b B
  Tip -> Tip

filled :: Array Int -> Int -> Map -> Map
filled keys at m = case Array.index keys at of
  Just key -> filled keys (at + 1) (store ("v" <> show at) key m)
  Nothing -> m

entries :: Map -> Array String
entries Tip = []
entries (Bin a v k b _) = entries a <> [ show k <> "=" <> v ] <> entries b

depth :: Map -> Int
depth Tip = 0
depth (Bin a _ _ b _) = 1 + max (depth a) (depth b)

main :: Effect Unit
main = do
  let keys = Array.mapWithIndex (\i _ -> (i * 13) `mod` 23) (Array.replicate 60 unit)
  let m = filled keys 0 Tip
  log (show (depth m) <> " " <> show (entries m))
