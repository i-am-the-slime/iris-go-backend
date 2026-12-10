module Main where

import Prelude hiding ((/))

import Data.Array as Array
import Data.Either (Either)
import Data.Generic.Rep (class Generic)
import Data.Show.Generic (genericShow)
import Effect (Effect)
import Effect.Console (log)
import Routing.Duplex (RouteDuplex', int, optional, param, parse, print, root, segment, string)
import Routing.Duplex.Generic (noArgs, sum)
import Routing.Duplex.Generic.Syntax ((/), (?))
import Routing.Duplex.Parser (RouteError)

data Route = Home | Post Int | Search { q :: String, page :: Int } | Tagged String

derive instance Generic Route _
derive instance Eq Route
instance Show Route where
  show = genericShow

route :: RouteDuplex' Route
route = root $ sum
  { "Home": noArgs
  , "Post": "post" / int segment
  , "Search": "search" ? { q: string, page: int }
  , "Tagged": "tag" / string segment
  }

-- routing-duplex escapes segments and query values with js-uri's encodeURIComponent and
-- decodes them back, failing on a malformed escape.
main :: Effect Unit
main = do
  Array.foldMap (\r -> [ print route r ]) routes # map log # Array.foldl (*>) (pure unit)
  Array.foldMap (\r -> [ show (parse route (print route r) == pure r) ]) routes # map log # Array.foldl (*>) (pure unit)
  Array.foldMap (\path -> [ path <> " -> " <> show (parse route path :: Either RouteError Route) ]) paths
    # map log
    # Array.foldl (*>) (pure unit)
  where
  routes = [ Home, Post 7, Search { q: "a b&c=d/é+😀", page: 2 }, Tagged "x/y?z#w", Tagged "!'()*~" ]
  paths = [ "/", "/post/12", "/tag/%E2%82%AC", "/tag/%E2%82", "/tag/%zz", "/search?q=a%2Bb+c&page=3", "/search?q=%&page=1" ]
