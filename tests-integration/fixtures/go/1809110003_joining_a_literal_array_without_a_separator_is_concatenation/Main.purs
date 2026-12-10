module Main where

import Prelude

import Data.Foldable (intercalate)
import Data.String (length)
import Data.String.Common (joinWith)

-- | `joinWith ""` of an array written out is one concatenation, as yoga-format's `fmt` builds.
greeting :: String -> Int -> String
greeting name count = joinWith "" [ "Hello, ", name, "! You have ", show count, " messages." ]

-- | So is `intercalate ""` of an array, and its literals join at compile time.
path :: String -> String -> String
path directory file = intercalate "" [ directory, "/", "sub", "/", file ]

-- | A single part is itself and none is the empty string.
single :: String -> String
single name = joinWith "" [ name ]

-- | A separator still joins with strings.Join.
listed :: String -> String -> String
listed left right = joinWith ", " [ left, right ]

main :: Array String
main = names >>= \name ->
  [ greeting name (length name), path name "notes.txt", single name, joinWith "" [], listed name "b" ]
  where
  names = [ "Ada", "Grace" ]
