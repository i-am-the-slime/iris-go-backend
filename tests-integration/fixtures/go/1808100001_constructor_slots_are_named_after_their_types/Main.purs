module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref as Ref

-- A slot is named after its type, and constructors sharing a slot share its name:
-- `Number1` and `Number2`, since `Rect` holds two.
data Shape = Circle Number | Square Number | Rect Number Number

-- An array is the plural of its element, other types run head and arguments together, and a
-- name longer than 24 characters is the head alone: `Either`.
data Payload
  = Numbers (Array Int)
  | Grid (Array (Array Int))
  | Label (Maybe String)
  | Options (Array (Maybe Int))
  | Flag Boolean
  | Outcome (Either (Maybe String) (Array (Maybe Boolean)))

-- A record or a function is named after its constructor: `Handler0`, `Handler1`.
data Handler = Handler { name :: String, weight :: Int } (Int -> Int)

-- A type named like the tag is numbered: `Tag1`.
data Tag = Tag String

-- Slots that no two constructors share are numbered in slot order: `Int1` and `Int2` for
-- `Pair`, `Int3` for `Mixed`.
data Tagged = Labelled Tag | Pair Int Int | Mixed Int Boolean

data Chain = End | Link Int Chain

area :: Shape -> Number
area = case _ of
  Circle radius -> 3.0 * radius * radius
  Square side -> side * side
  Rect width height -> width * height

size :: Payload -> Int
size = case _ of
  Numbers numbers -> sum numbers
  Grid rows -> sum (map sum rows)
  Label label -> fromMaybe 0 (String.length <$> label)
  Options options -> sum (map (fromMaybe 1) options)
  Flag flag -> if flag then 1 else 0
  Outcome outcome -> either (const 1) Array.length outcome

handle :: Handler -> Int -> Int
handle (Handler { weight } run) value = weight * run value

weigh :: Tagged -> Int
weigh = case _ of
  Labelled (Tag label) -> String.length label
  Pair left right -> left + right
  Mixed count flag -> if flag then count else negate count

chainSum :: Chain -> Int
chainSum = case _ of
  End -> 0
  Link value rest -> value + chainSum rest

main :: Effect Unit
main = do
  counter <- Ref.new 7
  count <- Ref.read counter
  let shapes = Array.range 1 count <#> \index -> shapeAt index (toNumber' index)
  check (if foldl (\total shape -> total + area shape) 0.0 shapes > 1.0 then 1 else 0)
  let payloads = [ Numbers (Array.range 1 count), Grid [ [ count ], [ 1, 2 ] ], Label (Just "seven"), Options [ Just count, Nothing ], Flag (count > 3), Outcome (Right [ Just true ]), Outcome (Left Nothing) ]
  check (sum (map size payloads))
  let handlers = Array.reverse (Array.range 1 count <#> \index -> Handler { name: "scaled", weight: index } (_ * index))
  check (sum (Array.mapWithIndex (\index handler -> handle handler index) handlers))
  check (sum (map weigh (Array.reverse (Array.range 1 count <#> taggedAt))))
  check (chainSum (foldl (\chain value -> Link value chain) End (Array.range 1 count)))
  where
  check value = when (value == 0) (throw "nothing")
  toNumber' value = if value > 6 then 7.0 else 1.0
  shapeAt index size = case index `mod` 3 of
    0 -> Circle size
    1 -> Square size
    _ -> Rect size 2.0
  taggedAt index = case index `mod` 3 of
    0 -> Labelled (Tag (show index))
    1 -> Pair index 1
    _ -> Mixed index (index > 4)
