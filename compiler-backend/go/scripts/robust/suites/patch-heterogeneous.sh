# heterogeneous' tests are values the type checker has to accept, and no Test.Main. The added
# Test.Main prints each of them, and applies the polymorphic folds and maps to records, so that
# both backends evaluate what the checker accepted. It has no bower.json, so its dependencies are
# listed here.
cat >Main.purs <<'PURS'
module Test.Main where

import Prelude

import Data.Either (Either(..))
import Effect (Effect)
import Effect.Console (log, logShow)
import Test.HList as HList
import Test.Interp as Interp
import Test.NFields as NFields
import Test.Record as Record
import Test.Variant as Variant

main :: Effect Unit
main = do
  logShow HList.testShow
  log HList.testShow2
  log Variant.test
  log Record.testShow
  logShow Record.testZip
  logShow Record.test1
  logShow (Record.testReplaceLeft :: { a :: Either String Int, b :: Either Int Int })
  logShow (Record.testReplaceRight :: { a :: Either String String, b :: Either Int Int })
  logShow (Record.testReplaceBoth { a: "x", b: 7 } { a: Left "hello", b: Right 1 })
  logShow (Record.testReplaceBoth { a: 3, b: "y" } { a: Right 9, b: Left "no" })
  logShow (Record.countLefts { a: Left 1, b: Right "x", c: Left true })
  logShow (Record.countRights { a: Left 1, b: Right "x", c: Left true })
  logShow (Record.countBoth { a: Left 1, b: Right "x", c: Left true, d: Right 2.5 })
  log (Record.showTwice { a: 1, b: "two", c: [ 3.0 ], d: { e: false } })
  log Interp.example
  logShow NFields.example
PURS
printf '%s\n' bifunctors either foldable-traversable functors maybe record tuples type-equality variant >>../deps
