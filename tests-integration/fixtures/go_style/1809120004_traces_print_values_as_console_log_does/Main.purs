module Main where

import Prelude

import Data.Either (Either(..))
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..))
import Debug (spy, spyWith, trace, traceM)
import Effect (Effect)
import Effect.Console (log)

data Shape = Circle Number | Square { side :: Int } | Empty

-- trace and spy print what they are given as console.log does, a string as it is and other
-- values formatted, data constructors by name with their fields, records over indented lines.
main :: Effect Unit
main = do
  traceM 42
  traceM 1.5
  traceM (-0.0)
  traceM "a string as it is"
  traceM 'c'
  traceM true
  traceM unit
  traceM [ 1, 2, 3 ]
  traceM [ "quoted", "with \"escapes\"\n" ]
  traceM ([] :: Array Int)
  traceM { a: 1, b: "two", c: [ true ] }
  traceM {}
  traceM { "not an identifier": 1 }
  traceM (Just 3)
  traceM (Nothing :: Maybe Int)
  traceM (Right "r" :: Either Int String)
  traceM (1 : 2 : Nil)
  traceM [ Circle 1.0, Square { side: 2 }, Empty ]
  log $ show (spy "spied" 41 + 1)
  log $ spyWith "shown" show (Just 1) # const "after spyWith"
  trace { traced: [ 1.5 ] } \_ -> log "after trace"
  log "done"
