module Main where

import Prelude

import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), maybe)
import Data.Profunctor (dimap)
import Data.Profunctor.Choice (class Choice, right)
import Data.Profunctor.Star (Star(..))
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Console (logShow)

type Prism s t a b = forall p. Choice p => p a b -> p s t

prism :: forall s t a b. (b -> t) -> (s -> Either t a) -> Prism s t a b
prism to fro pab = dimap fro (either identity identity) (right (dimap identity to pab))

-- | The checker instantiates the `Prism` at the result of `$`, not at `prism`.
justWithDollar :: forall a b. Prism (Maybe a) (Maybe b) a b
justWithDollar = prism Just $ maybe (Left Nothing) Right

justWithHash :: forall a b. Prism (Maybe a) (Maybe b) a b
justWithHash = maybe (Left Nothing) Right # prism Just

leftWithDollar :: forall a b c. Prism (Either a c) (Either b c) a b
leftWithDollar = prism Left $ either Right (Left <<< Right)

main :: Effect Unit
main = do
  logShow (justWithDollar (_ <> "!") (Just "Hello"))
  logShow (justWithDollar (_ <> "!") Nothing)
  logShow (justWithHash (_ * 2) (Just 21))
  logShow (leftWithDollar show (Left 7 :: Either Int Boolean))
  logShow (leftWithDollar show (Right true :: Either Int Boolean))
  logShow (unwrap (justWithDollar (Star \n -> [ n, n + 1 ])) (Just 1))
  logShow (unwrap (justWithHash (Star \n -> [ n ])) (Nothing :: Maybe Int))
