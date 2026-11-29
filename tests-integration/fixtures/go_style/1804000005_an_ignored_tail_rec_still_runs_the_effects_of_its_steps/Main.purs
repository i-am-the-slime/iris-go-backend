module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)

main :: Effect Unit
main = do
  log "-- an ignored tailRec whose step runs an effect still runs it on every step"
  count <- Ref.new 0
  let looped = ignore (tailRec (\state -> if state.index >= 3 then Done state.total else Loop { total: bump count 1 state.total, index: state.index + 1 }) { total: 0, index: 0 })
  Ref.read count >>= \seen -> log (show (looped + seen))

bump :: Ref.Ref Int -> Int -> Int -> Int
bump count amount value = unsafePerformEffect (Ref.modify_ (_ + amount) count *> pure (value + amount))

ignore :: Int -> Int
ignore _ = 0
