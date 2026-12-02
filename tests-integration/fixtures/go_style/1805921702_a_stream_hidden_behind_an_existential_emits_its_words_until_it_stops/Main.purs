module Main where

import Prelude

import Data.Either (Either(..))
import Data.String as String
import Effect (Effect)
import Effect.Console (log)
import Stream (Stream, andThen, done, resume, step)

data Emit a = Emit String a

instance Functor Emit where
  map f (Emit word next) = Emit word (f next)

emit :: String -> Stream Emit Effect Unit
emit word = step \_ -> pure (Right (Emit word (done unit)))

relabel :: (forall x. Emit x -> Emit x) -> Stream Emit Effect String -> Stream Emit Effect String
relabel label stream = step \_ -> resume stream <#> case _ of
  Left result -> Left result
  Right emitted -> Right (map (relabel label) (label emitted))

shout :: forall x. Emit x -> Emit x
shout (Emit word next) = Emit (String.toUpper word) next

drain :: Stream Emit Effect String -> Effect Unit
drain stream = resume stream >>= case _ of
  Left result -> log ("stopped with " <> result)
  Right (Emit word rest) -> do
    log word
    drain rest

main :: Effect Unit
main = do
  let words = emit "one" `andThen` \_ -> emit "two" `andThen` \_ -> done "three"
  drain words
  drain (relabel shout words)
  drain (done "nothing")
