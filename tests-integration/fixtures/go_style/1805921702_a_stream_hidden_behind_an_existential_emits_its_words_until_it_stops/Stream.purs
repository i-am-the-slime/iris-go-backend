module Stream where

import Prelude

import Data.Either (Either(..))
import Data.Exists (Exists, mkExists, runExists)

data Stream f m a
  = Step (Unit -> m (Either a (f (Stream f m a))))
  | Bind (Exists (Bound f m a))

data Bound f m a x = Bound (Unit -> Stream f m x) (x -> Stream f m a)

step :: forall f m a. (Unit -> m (Either a (f (Stream f m a)))) -> Stream f m a
step = Step

done :: forall f m a. Applicative m => a -> Stream f m a
done value = Step \_ -> pure (Left value)

andThen :: forall f m a b. Stream f m a -> (a -> Stream f m b) -> Stream f m b
andThen stream next = Bind (mkExists (Bound (\_ -> stream) next))

resume :: forall f m a. Functor f => Monad m => Stream f m a -> m (Either a (f (Stream f m a)))
resume = case _ of
  Step run -> run unit
  Bind bound -> runExists resumeBound bound
  where
  resumeBound :: forall x. Bound f m a x -> m (Either a (f (Stream f m a)))
  resumeBound (Bound first next) = case first unit of
    Step run -> run unit >>= case _ of
      Left value -> resume (next value)
      Right rest -> pure (Right (map (\stream -> andThen stream next) rest))
    Bind inner -> runExists (\(Bound innerFirst innerNext) -> resume (andThen (innerFirst unit) \x -> andThen (innerNext x) next)) inner
