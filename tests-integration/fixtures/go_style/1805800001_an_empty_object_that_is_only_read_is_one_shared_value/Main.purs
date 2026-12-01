module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sum)
import Data.Map (Map)
import Data.Map as Map
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object (Object)
import Foreign.Object as Object

type Response = { status :: Int, headers :: Object String, body :: String }

type Routed = { status :: Int, params :: Map String String, body :: String }

noHeaders :: Object String
noHeaders = Object.empty

respond :: Int -> Response
respond n = { status: 200, headers: Object.empty, body: show n }

respondPlain :: Int -> Response
respondPlain n = { status: if n > 0 then 200 else 500, headers: noHeaders, body: "plain " <> show n }

route :: Int -> Routed
route n = { status: 404, params: Map.empty, body: show n }

counts :: Object Int
counts = Object.empty

main :: Effect Unit
main = do
  let responses = Array.range 1 1000 <#> respond
  let plain = Array.range 1 1000 <#> respondPlain
  let routed = Array.range 1 1000 <#> route
  log (show (sum (responses <#> \r -> Object.size r.headers + r.status)))
  log (show (sum (plain <#> \r -> Object.size r.headers + r.status)))
  log (show (sum (routed <#> \r -> Map.size r.params + r.status)))
  for_ (Array.take 2 responses <> Array.take 1 plain) \r ->
    log (r.body <> " " <> show (Object.toUnfoldable r.headers :: Array _))
  log (show (Object.isEmpty counts) <> " " <> show (Object.lookup "a" counts))
  log (show (Object.toUnfoldable noHeaders :: Array _))
