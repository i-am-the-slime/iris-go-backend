module Main where

import Prelude

import Data.Array as Array
import Data.Date (canonicalDate)
import Data.DateTime (DateTime(..))
import Data.Either (either)
import Data.Enum (class BoundedEnum, toEnum)
import Data.Formatter.DateTime as DateTime
import Data.Formatter.Number (formatNumber, formatOrShowNumber, unformatNumber)
import Data.Maybe (fromMaybe)
import Data.String as String
import Data.Time (Time(..))
import Effect (Effect)
import Effect.Console (log)

-- Number formats round each value's integer and fraction digits as JavaScript's Math.round does
-- and write the integers as Number::toString does, also beyond 2^31 and from 1e21 on; date and
-- time formats write and read every field.
main :: Effect Unit
main = do
  Array.foldMap (\pattern -> [ pattern <> " | " <> String.joinWith " | " (values <#> formatOrShowNumber pattern) ]) patterns
    # map log
    # Array.foldl (*>) (pure unit)
  log $ String.joinWith " | " (texts <#> \text -> either identity show (unformatNumber "0,0.00" text))
  log $ String.joinWith " | " (dateFormats <#> \format -> either identity identity (DateTime.formatDateTime format moment))
  log $ String.joinWith " | " (dateFormats <#> \format -> either identity show (DateTime.formatDateTime format moment >>= DateTime.unformatDateTime format))
  where
  patterns = [ "0.00", "00.000", "0,0.0", "+0.0", "0a", "0.00a", "000", "0,0" ]
  values = [ 0.0, -0.0, 0.5, 1.005, 100.1, 2.675, -1.5, 1234567.891, 2147483648.5, 1.0e15 + 0.3, 1.0e21, 123456789012345680000.0, 0.125, 99.995 ]
  texts = [ "1,234.50", "12.00", "-1,000.25", "1,23.00", "abc" ]
  dateFormats = [ "YYYY-MM-DD HH:mm:ss.SSS", "dddd, MMMM DD YYYY hh:mm a", "X", "YY/MM/DD HH:mm:ss.SS", "x" ]
  moment = DateTime
    (canonicalDate (enum 2024) (enum 2) (enum 29))
    (Time (enum 13) (enum 5) (enum 9) (enum 7))
  enum :: forall a. Bounded a => BoundedEnum a => Int -> a
  enum = fromMaybe bottom <<< toEnum
