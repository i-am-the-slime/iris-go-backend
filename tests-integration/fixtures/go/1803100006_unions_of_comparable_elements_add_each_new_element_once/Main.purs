module Main where

import Prelude

import Data.Array as Array

tagsOf :: Array String -> Array String -> Array String
tagsOf own inherited = Array.union own (inherited <#> \tag -> "inherited:" <> tag)

main :: Array String -> Array String -> Array String
main = tagsOf
