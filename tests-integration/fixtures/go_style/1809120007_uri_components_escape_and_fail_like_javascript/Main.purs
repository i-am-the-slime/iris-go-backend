module Main where

import Prelude

import Data.Array as Array
import Data.Enum (toEnum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)
import JSURI (decodeFormURLComponent, decodeURI, decodeURIComponent, encodeFormURLComponent, encodeURI, encodeURIComponent)

-- Every js-uri function on texts that escape, keep, or fail: lone surrogates, a `%` without two
-- hex digits, truncated, overlong, surrogate and out-of-range UTF-8, and the reserved characters
-- decodeURI keeps escaped.
main :: Effect Unit
main = do
  Array.foldMap (\text -> [ describe text ]) texts # map log # Array.foldl (*>) (pure unit)
  log $ "round trips: " <> show (Array.length (Array.filter roundTrips everyCodeUnit))
  log $ "lone surrogates fail: " <> show (Array.all (\text -> encodeURIComponent text == Nothing) loneSurrogates)
  where
  describe text = show text <> " -> " <> String.joinWith " | " (functions <#> \f -> fromMaybe "Nothing" (f text))
  functions = [ encodeURIComponent, encodeFormURLComponent, encodeURI, decodeURIComponent, decodeFormURLComponent, decodeURI ]
  roundTrips text = (encodeURIComponent text >>= decodeURIComponent) == Just text
    && (encodeFormURLComponent text >>= decodeFormURLComponent) == Just text
    && (encodeURI text >>= decodeURI) == Just text

texts :: Array String
texts =
  [ "", "abc", "a b", "a+b", "!'()*", "-_.~", "[]", ";/?:@&=+$,#", "%", "100%", "%%41", "%2", "%zz", "%g1"
  , "%41", "%7e%7E", "%20", "%2B", "%2b", "a%20b+c", "ä€𝐀", "\n\t\r", "\x00\x1F\x7F", "\x80\xFF"
  , "%e2%82%ac", "%E2%82%AC", "%E2%82", "%E2%82%41", "%E2%82%", "%C0%80", "%C1%BF", "%C2%80", "%ED%A0%80"
  , "%ED%9F%BF", "%EE%80%80", "%F0%9D%90%80", "%F4%8F%BF%BF", "%F4%90%80%80", "%F8%88%80%80%80", "%FF", "%80"
  , "%23%3B%2f%3f%3A%40%26%3D%2B%24%2C", "%5B%5D", "http://example.com/a b/?q=1&r=ä#frag", "%2541"
  ]
    <> loneSurrogates
    <> [ lone 0xD800 <> "%41", "%F0%9F%98" <> lone 0xDE00 ]

loneSurrogates :: Array String
loneSurrogates = [ lone 0xD800, lone 0xDBFF, lone 0xDC00, lone 0xDFFF, "a" <> lone 0xDC00 <> "b", lone 0xDC00 <> lone 0xD800 ]

lone :: Int -> String
lone unit = maybe "" CodeUnits.singleton (toEnum unit)
  where
  maybe default f = case _ of
    Just value -> f value
    Nothing -> default

everyCodeUnit :: Array String
everyCodeUnit = Array.mapMaybe (\unit -> CodeUnits.singleton <$> toEnum unit) (Array.range 0 0xD7FF <> Array.range 0xE000 0xFFFF)
  <> [ "𝐀", "😀x", "\x10FFFF" ]
