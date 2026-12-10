module Main where

import Prelude

import Data.Symbol (reflectSymbol)
import Effect (Effect)
import Effect.Console (log)
import Foreign (isUndefined, tagOf, typeOf, unsafeToForeign)
import Literals.Undefined (undefined)
import Record.Studio.Shrink (shrink)
import Record.Studio.SingletonRecord (key, value)

-- A singleton record's value and key, a shrunk record, and literals' undefined, which reads as
-- JavaScript's undefined through Foreign as Unit's value does.
main :: Effect Unit
main = do
  log (value { only: "one" })
  log (show (value { n: 41 } + 1))
  log (show (value { nested: { deep: [ 1, 2 ] } }))
  log (reflectSymbol (key { label: true }))
  log (show (shrink { a: 1, b: "two", c: 3.0 } :: { a :: Int, c :: Number }))
  log (typeOf (unsafeToForeign undefined) <> " " <> tagOf (unsafeToForeign undefined) <> " " <> show (isUndefined (unsafeToForeign undefined)))
  log (typeOf (unsafeToForeign unit) <> " " <> show (isUndefined (unsafeToForeign unit)))
