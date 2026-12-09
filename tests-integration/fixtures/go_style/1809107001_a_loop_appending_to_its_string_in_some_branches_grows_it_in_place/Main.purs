module Main where

import Prelude

import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Effect (Effect)
import Effect.Console (log)

-- A self-recursive loop that passes its string on appended to in one branch and unchanged in
-- the other.
positionsOfX :: String -> Int -> String -> String
positionsOfX s i acc = case CU.charAt i s of
  Nothing -> acc
  Just c -> positionsOfX s (i + 1) (if c == 'x' then acc <> show i else acc)

-- The same choice bound by a let before the call.
positionsOfY :: String -> Int -> String -> String
positionsOfY s i acc = case CU.charAt i s of
  Nothing -> acc
  Just c -> do
    let next = if c == 'y' then acc <> show i <> "," else acc
    positionsOfY s (i + 1) next

-- A case with several appending alternatives and one that passes the string on.
marks :: String -> Int -> String -> String
marks s i acc = case CU.charAt i s of
  Nothing -> acc
  Just c -> marks s (i + 1)
    ( case c of
        'x' -> acc <> "X"
        'y' -> acc <> "Y" <> show i
        _ -> acc
    )

-- Every branch appends, one of them in a nested if.
evensAndDashes :: Int -> String -> String
evensAndDashes i acc
  | i > 6 = acc
  | otherwise = evensAndDashes (i + 1)
      (if i `mod` 2 == 0 then acc <> show i else if i == 3 then acc <> "!" else acc <> "-")

main :: Effect Unit
main = do
  log (positionsOfX "axbxx" 0 "")
  log (positionsOfX "" 0 "start")
  log (positionsOfX "xxé日x" 0 "é:")
  log (positionsOfY "yay by" 0 "")
  log (marks "axbyxy" 0 "s")
  log (evensAndDashes 0 "")
  log (evensAndDashes 0 "seed ")
