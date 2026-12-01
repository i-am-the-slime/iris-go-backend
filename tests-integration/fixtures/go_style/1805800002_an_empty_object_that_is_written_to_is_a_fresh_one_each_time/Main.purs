module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object (Object)
import Foreign.Object as Object
import Foreign.Object.ST as STObject

type Response = { status :: Int, headers :: Object String, body :: String }

noHeaders :: Object String
noHeaders = Object.empty

respond :: Int -> Response
respond n = { status: 200, headers: Object.empty, body: show n }

withLength :: Int -> Response
withLength n = do
  let response = respond n
  response { headers = Object.insert "length" (show n) response.headers }

numbered :: Int -> Object Int
numbered n = foldl (\table index -> Object.insert (show index) (index * n) table) Object.empty (Array.range 1 n)

pair :: Int -> Object Int
pair n = Object.insert "b" (n + 1) (Object.insert "a" n Object.empty)

trimmed :: Int -> Object Int
trimmed n = Object.delete "a" (pair n)

built :: Int -> Object Int
built n = Object.runST do
  table <- STObject.new
  for_ (Array.range 1 n) \index -> STObject.poke ("k" <> show index) index table
  pure table

thawed :: Int -> Object Int
thawed n = Object.runST do
  table <- Object.thawST Object.empty
  _ <- STObject.poke "n" n table
  pure table

grown :: Int -> Object String
grown n = foldl (\headers index -> Object.insert ("x" <> show index) "y" headers) noHeaders (Array.range 1 n)

entries :: forall a. Show a => Object a -> String
entries table = show (Object.toUnfoldable table :: Array _)

main :: Effect Unit
main = do
  for_ (Array.range 1 3) \n -> do
    log (entries (withLength n).headers <> " " <> entries (respond n).headers)
    log (entries (numbered n) <> " " <> entries (pair n) <> " " <> entries (trimmed n))
    log (entries (built n) <> " " <> entries (thawed n) <> " " <> entries (grown n))
  let first = numbered 2
  let second = numbered 3
  log (entries first <> " " <> entries second)
  let unioned = Object.union (pair 7) Object.empty
  log (entries unioned <> " " <> entries (Object.fromFoldable [ "z" /\ 1, "y" /\ 2 ]))
  log (entries noHeaders <> " " <> entries (respond 9).headers <> " " <> show (Object.size (Object.empty :: Object Int)))
