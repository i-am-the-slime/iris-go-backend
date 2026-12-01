module Main where

import Prelude

import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console (log)

type Church a = (a -> a) -> a -> a

zeroC :: forall a. Church a
zeroC _ x = x

succC :: forall a. Church a -> Church a
succC n f x = f (n f x)

succInside :: forall a. Church a -> Church a
succInside n f x = n f (f x)

mulC :: forall a. Church a -> Church a -> Church a
mulC m n f x = m (n f) x

fromInt :: Int -> Church Int
fromInt 0 = zeroC
fromInt n = succC (fromInt (n - 1))

fromIntInside :: Int -> Church Int
fromIntInside 0 = zeroC
fromIntInside n = succInside (fromIntInside (n - 1))

toInt :: Church Int -> Int
toInt n = n (\x -> x + 1) 0

main :: Effect Unit
main = do
  for_ [ 0, 1, 3, 7 ] \n -> do
    log (show (toInt (fromInt n)))
    log (show (toInt (mulC (fromInt n) (fromIntInside (n + 2)))))
    log (show (fromInt n (\x -> x - 3) 100))
    log (show (fromIntInside n (\x -> 5 + x) n))
    log (show (mulC (fromInt n) (mulC (fromInt 2) (fromIntInside n)) (\x -> x + n) (-1)))
    log (show (fromInt n (\x -> x * 2) 1))
