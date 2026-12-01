module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.HashMap (HashMap)
import Data.HashMap as HashMap
import Effect (Effect)
import Effect.Console (log)

type Cell = { row :: Int, column :: Int }

type Sheet = { name :: Int, cells :: HashMap Cell Int }

blank :: Int -> Sheet
blank name = { name, cells: HashMap.empty }

filled :: Int -> Sheet
filled name = { name, cells: HashMap.insert { row: name, column: 1 } name HashMap.empty }

main :: Effect Unit
main = do
  let blanks = Array.range 1 1000 <#> blank
  let fills = Array.range 1 3 <#> filled
  log (show (sum (blanks <#> \sheet -> HashMap.size sheet.cells + sheet.name)))
  log (show (fills <#> \sheet -> HashMap.toArrayBy (\cell value -> cell.row + cell.column + value) sheet.cells))
  log (show (HashMap.lookup { row: 2, column: 1 } (Array.foldl (\cells sheet -> HashMap.union cells sheet.cells) HashMap.empty fills)))
