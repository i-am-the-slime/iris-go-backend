module Main where

import Prelude

import Data.Foldable (intercalate)
import Data.Either (Either(..))
import Data.Function.Uncurried (runFn3, runFn4)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..), fst, snd)
import Decode (firstOfImpl, lookupImpl, parseDigitImpl)
import Effect (Effect)

newtype Constructors = Constructors
  { failWith :: forall a b. a -> Either a b
  , succeedWith :: forall a b. b -> Either a b
  , present :: forall a. a -> Maybe a
  , absent :: forall a. Maybe a
  , firstHalf :: forall x y. Tuple x y -> x
  }

constructors :: Constructors
constructors = Constructors
  { failWith: Left, succeedWith: Right, present: Just, absent: Nothing, firstHalf: fst }

parseDigit :: String -> Either String Int
parseDigit = runFn3 parseDigitImpl Left Right

lookup :: Int -> Array String -> Maybe String
lookup = runFn4 lookupImpl Nothing Just

firstOf :: Array (Tuple String Int) -> String
firstOf = runFn3 firstOfImpl fst snd

main :: Effect String
main = do
  let Constructors built = constructors
  pure $ intercalate "\n"
    [ show (built.failWith 1 :: Either Int String) <> " " <> show (built.succeedWith "ok" :: Either Int String)
    , show (built.present 'p') <> " " <> show (built.absent :: Maybe Boolean) <> " " <> show (built.firstHalf (Tuple 2.5 "half"))
    , show (parseDigit "7") <> " " <> show (parseDigit "x")
    , show (lookup 1 [ "zero", "one" ]) <> " " <> show (lookup 5 [ "zero" ])
    , firstOf [ Tuple "first" 1, Tuple "second" 2 ] <> " " <> show (firstOf [])
    ]
