module Main where

import Prelude

import Control.Monad.Except (runExcept)
import Data.Array (intercalate)
import Data.DateTime (DateTime)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.JSDate (JSDate)
import Data.JSDate as JSDate
import Data.Maybe (Maybe)
import Data.Number (infinity, nan)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (message, try)
import Foreign (tagOf, unsafeToForeign)

-- A JSDate is its time value: whole milliseconds within 8.64e15 of the epoch, or NaN. Only UTC is
-- read here, so that the output does not depend on the time zone the test runs in.
main :: Effect Unit
main = do
  for_ times \time -> describe ("fromTime " <> show time) (JSDate.fromTime time)
  for_ components \parts -> describe ("jsdate " <> showParts parts) (JSDate.jsdate parts)
  for_ texts \text -> JSDate.parse text >>= describe ("parse " <> show text)
  for_ times \time -> do
    let date = JSDate.fromTime time
    let asForeign = unsafeToForeign date
    log $ tagOf asForeign <> " " <> show (runExcept (JSDate.readDate asForeign)) <> " " <> show (roundTrip date)
  log $ show (JSDate.fromTime 1.0 < JSDate.fromTime 2.0) <> " " <> show (JSDate.fromTime 1.5 == JSDate.fromTime 1.0)
  where
  roundTrip :: JSDate -> Maybe DateTime
  roundTrip date = JSDate.toDateTime date <#> JSDate.fromDateTime >>= JSDate.toDateTime

describe :: String -> JSDate -> Effect Unit
describe label date = do
  iso <- try (JSDate.toISOString date)
  log $ label <> ": " <> intercalate " " fields <> " | " <> JSDate.toUTCString date <> " | " <> isoText iso
  where
  fields = map show
    [ JSDate.getTime date
    , JSDate.getUTCFullYear date
    , JSDate.getUTCMonth date
    , JSDate.getUTCDate date
    , JSDate.getUTCDay date
    , JSDate.getUTCHours date
    , JSDate.getUTCMinutes date
    , JSDate.getUTCSeconds date
    , JSDate.getUTCMilliseconds date
    ]
  isoText = case _ of
    Left error -> "threw " <> message error
    Right text -> text

type Parts =
  { year :: Number, month :: Number, day :: Number, hour :: Number, minute :: Number, second :: Number, millisecond :: Number }

showParts :: Parts -> String
showParts parts = intercalate "," (map show [ parts.year, parts.month, parts.day, parts.hour, parts.minute, parts.second, parts.millisecond ])

times :: Array Number
times =
  [ 0.0, -1.0, 1.5, -1.5, 0.9999, 1546300800000.0, -62198755200000.0
  , 8.64e15, -8.64e15, 8.64e15 + 1.0, 253402300800000.0, nan, infinity
  ]

-- Components carry into the next unit, a year from 0 to 99 is taken literally, any NaN or
-- infinity makes the Date invalid, and so does a time value beyond 8.64e15.
components :: Array Parts
components =
  [ parts 2019.0 0.0 1.0 0.0 0.0 0.0 0.0
  , parts 0.0 0.0 1.0 0.0 0.0 0.0 0.0
  , parts 99.5 11.0 31.0 23.0 59.0 59.0 999.0
  , parts (-1.0) 0.0 1.0 0.0 0.0 0.0 0.0
  , parts 275760.0 8.0 13.0 0.0 0.0 0.0 1.0
  , parts 2019.0 (-13.0) 0.0 0.0 0.0 0.0 0.0
  , parts 2019.0 0.0 32.0 25.0 61.0 61.0 1001.0
  , parts 2019.7 1.7 1.7 1.7 1.7 1.7 1.7
  , parts 2019.0 (-1.7) (-1.7) (-1.7) (-1.7) (-1.7) (-1.7)
  , parts 2019.0 nan 1.0 0.0 0.0 0.0 0.0
  , parts 50.0 nan 1.0 0.0 0.0 0.0 0.0
  , parts 2019.0 0.0 1.0 0.0 0.0 0.0 infinity
  ]
  where
  parts year month day hour minute second millisecond = { year, month, day, hour, minute, second, millisecond }

-- ISO strings with a date only or an offset, which mean the same in every time zone.
texts :: Array String
texts =
  [ "2019", "2019-01", "2019-02-29", "2019-02-31", "2019-02-32", "2019-13-01"
  , "2019-01-01T24:00Z", "2019-01-01T24:00:01Z", "2019-01-01t10:00z", "2019-01-01 10:00Z"
  , "2022-01-01:00:00:00Z", "2019-01-01T10:00:00.123456Z", "2019-01-01T10:00:00-0530"
  , "2019-01-01T10:00:00+23:59", "2019-01-01T10:00:00+24:00", "+275760-09-13T00:00:00.000Z"
  , "-271821-04-19T23:59:59.999Z", "-000001-01-01T00:00:00Z"
  , "Tue, 01 Jan 2019 00:00:00 GMT", "Thu, 01 Jan 1970 00:00:00 GMT-0400"
  , "Mon Jan 01 2019 00:00:00 GMT-0500 (EST)", "", "nonsense"
  ]
