module Main where

import Prelude

import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Undefined.NoProblem (Opt, opt, toMaybe, undefined, (!), (?))
import Data.Undefined.NoProblem as NP
import Data.Undefined.NoProblem.Closed as Closed
import Effect (Effect)
import Effect.Console (log)
import Literals.Undefined as U
import Untagged.Union (type (|+|), UndefinedOr, asOneOf, getLeft, getRight, maybeToUor, toEither1, uorToMaybe)

type Options = { name :: String, size :: Opt Int, tag :: Opt String }

describe :: Options -> String
describe o = o.name <> " " <> show (toMaybe o.size) <> " " <> show (o.tag ! "none")

-- untagged-union's OneOf and undefined-is-not-a-problem's Opt hold a JavaScript value that the
-- libraries take apart with typeof: an Int, a Number, a String, a Boolean, a record or undefined,
-- and a record that NoProblem's coerce widens has undefined in each Opt field it lacks.
main :: Effect Unit
main = do
  let present = maybeToUor (Just "hello") :: UndefinedOr String
  let absent = maybeToUor Nothing :: UndefinedOr String
  log (show (uorToMaybe present) <> " " <> show (uorToMaybe absent))
  let o = opt 3 :: Opt Int
  let u = undefined :: Opt Int
  log (show (toMaybe o) <> " " <> show (toMaybe u) <> " " <> show (u ! 0) <> " " <> show (NP.isUndefined u) <> " " <> show (u == u) <> show (o == u))
  log (show (toMaybe (o ? \n -> opt (n + 1))) <> show (toMaybe (u ? \n -> opt (n + 1))))
  let unions = [ asOneOf 1, asOneOf "two", asOneOf true ] :: Array (Int |+| String |+| Boolean)
  for_ unions \v -> case toEither1 v of
    Left i -> log ("int " <> show i)
    Right rest -> case toEither1 rest of
      Left s -> log ("string " <> s)
      Right b -> log ("bool " <> show b)
  let numberOrInt = [ asOneOf 1.5, asOneOf 2 ] :: Array (Int |+| Number)
  for_ numberOrInt \v -> log (show (getLeft v) <> " " <> show (getRight v))
  let recordOrString = [ asOneOf { a: 1 }, asOneOf "s" ] :: Array ({ a :: Int } |+| String)
  for_ recordOrString \v -> log (show (map _.a (getLeft v)) <> " " <> show (getRight v))
  let undefinedOrInt = [ asOneOf U.undefined, asOneOf 4 ] :: Array (U.Undefined |+| Int)
  for_ undefinedOrInt \v -> log (show (getRight v))
  log (describe (Closed.coerce { name: "a" }))
  log (describe (Closed.coerce { name: "b", size: 2 }))
  log (describe (Closed.coerce { name: "c", tag: "t", size: 5 }))
  let optRecord = opt { x: 1, y: [ "a" ] } :: Opt { x :: Int, y :: Array String }
  log (show (toMaybe optRecord) <> " " <> show (toMaybe (NP.undefined :: Opt { x :: Int })))
  let nested = Closed.coerce { outer: { inner: 1 } } :: { outer :: { inner :: Int, extra :: Opt Boolean } }
  log (show nested.outer.inner <> " " <> show (toMaybe nested.outer.extra))
