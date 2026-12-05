module Main where

import Prelude

import Control.Monad.Rec.Class (class MonadRec, Step(..), tailRecM)
import Control.Monad.State (State, modify_, runState)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..), snd)
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref as Ref

type ParseState = { input :: String, position :: Int }

newtype ParserT m a = ParserT
  ( forall r
     . ParseState
    -> ((Unit -> r) -> r)
    -> (m (Unit -> r) -> r)
    -> (ParseState -> String -> r)
    -> (ParseState -> a -> r)
    -> r
  )

data RunParser m a
  = More (Unit -> RunParser m a)
  | Lift (m (Unit -> RunParser m a))
  | Stop ParseState (Either String a)

instance Functor (ParserT m) where
  map f (ParserT k) = ParserT \state1 more lift throw done ->
    more \_ -> k state1 more lift throw \state2 a -> more \_ -> done state2 (f a)

instance Apply (ParserT m) where
  apply = ap

instance Applicative (ParserT m) where
  pure a = ParserT \state1 _ _ _ done -> done state1 a

instance Bind (ParserT m) where
  bind (ParserT k1) next = ParserT \state1 more lift throw done ->
    more \_ -> k1 state1 more lift throw \state2 a -> more \_ -> do
      let ParserT k2 = next a
      k2 state2 more lift throw done

instance Monad (ParserT m)

liftParser :: forall m a. Functor m => m a -> ParserT m a
liftParser m = ParserT \state1 _ lift _ done -> lift (map (\a _ -> done state1 a) m)

runParserT :: forall m a. MonadRec m => String -> ParserT m a -> m (Tuple (Either String a) ParseState)
runParserT input (ParserT k1) =
  tailRecM go \_ -> k1 { input, position: 0 } More Lift (\state2 err -> Stop state2 (Left err)) (\state2 res -> Stop state2 (Right res))
  where
  go step = case step unit of
    More next -> go next
    Lift m -> Loop <$> m
    Stop state res -> pure (Done (Tuple res state))

nextIs :: forall m. Char -> ParserT m Boolean
nextIs wanted = ParserT \state _ _ _ done -> case CodeUnits.charAt state.position state.input of
  Just char | char == wanted -> done state { position = state.position + 1 } true
  _ -> done state false

countFrom :: Unit -> ParserT (State Int) Unit
countFrom _ = do
  isA <- nextIs 'a'
  when isA do
    liftParser (modify_ (_ + 1))
    countFrom unit

countAs :: String -> Int
countAs src = snd (runState (runParserT src (countFrom unit)) 0)

main :: Effect Unit
main = do
  source <- Ref.read =<< Ref.new "aaaab"
  when (countAs source /= 4 || countAs "" /= 0) do
    throw "the parser counted wrong"
