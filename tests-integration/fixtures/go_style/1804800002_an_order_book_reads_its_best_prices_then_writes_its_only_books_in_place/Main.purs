module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- the best price is looked up before the book that holds it is written"
  let final = foldl submit { bids: Map.empty, asks: Map.empty, trades: 0, volume: 0 } (Array.range 1 60 <#> order)
  log (show (Map.toUnfoldable final.bids :: Array _))
  log (show (Map.toUnfoldable final.asks :: Array _))
  log (show final.trades <> " " <> show final.volume)

type Book = { bids :: Map Int Int, asks :: Map Int Int, trades :: Int, volume :: Int }

data Order = Buy Int Int | Sell Int Int | Cancel Int

order :: Int -> Order
order n = case n `mod` 5 of
  0 -> Cancel (95 + n `mod` 10)
  1 -> Buy (90 + n `mod` 13) (1 + n `mod` 4)
  2 -> Sell (95 + n `mod` 11) (1 + n `mod` 3)
  3 -> Buy (93 + n `mod` 9) 2
  _ -> Sell (92 + n `mod` 7) 1

submit :: Book -> Order -> Book
submit book = case _ of
  Buy price quantity -> case Map.findMin book.asks of
    Just best | best.key <= price -> do
      let traded = min quantity best.value
      let rest = best.value - traded
      book
        { asks = if rest == 0 then Map.delete best.key book.asks else Map.insert best.key rest book.asks
        , trades = book.trades + 1
        , volume = book.volume + traded * best.key
        }
    _ -> book { bids = Map.insertWith (+) price quantity book.bids }
  Sell price quantity -> do
    let best = Map.findMax book.bids
    let resting = fromMaybe 0 (Map.lookup price book.asks)
    case best of
      Just { key, value } | key >= price -> book
        { bids = Map.delete key book.bids
        , asks = if value < quantity then Map.insert price (resting + quantity - value) book.asks else book.asks
        , trades = book.trades + 1
        , volume = book.volume + min value quantity * key
        }
      _ -> do
        let asks = Map.insert price (resting + quantity) book.asks
        book { asks = asks, trades = book.trades + Map.size asks - Map.size book.asks, volume = book.volume + maybe 0 _.key (Map.findMin book.asks) }
  Cancel price
    | Map.member price book.bids -> book { bids = Map.delete price book.bids }
    | otherwise -> book { asks = Map.alter (map (_ - 1) >=> \left -> if left > 0 then Just left else Nothing) price book.asks }
