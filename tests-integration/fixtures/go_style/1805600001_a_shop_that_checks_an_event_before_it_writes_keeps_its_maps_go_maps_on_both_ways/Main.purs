module Main where

import Prelude

import Control.Monad (when)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex, foldrWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

data Problem = UnknownProduct | OutOfStock | NotInCart | EmptyCart

describe :: Problem -> String
describe = case _ of
  UnknownProduct -> "unknown product"
  OutOfStock -> "out of stock"
  NotInCart -> "not in cart"
  EmptyCart -> "empty cart"

data Event = AddToCart Int Int | RemoveFromCart Int Int | Checkout | Restock Int Int

type Product = { price :: Int, stock :: Int }

type Shop =
  { inventory :: Map Int Product
  , cart :: Map Int Int
  , sold :: Map Int Int
  , problems :: Map String Int
  , revenue :: Int
  }

findProduct :: Int -> Shop -> Either Problem Product
findProduct sku shop = case Map.lookup sku shop.inventory of
  Nothing -> Left UnknownProduct
  Just product -> Right product

inCart :: Int -> Shop -> Int
inCart sku shop = fromMaybe 0 (Map.lookup sku shop.cart)

applyEvent :: Event -> Shop -> Either Problem Shop
applyEvent event shop = case event of
  AddToCart sku quantity -> do
    product <- findProduct sku shop
    when (inCart sku shop + quantity > product.stock) (Left OutOfStock)
    pure shop { cart = Map.insertWith (+) sku quantity shop.cart }
  RemoveFromCart sku quantity -> case Map.lookup sku shop.cart of
    Nothing -> Left NotInCart
    Just held
      | held <= quantity -> Right shop { cart = Map.delete sku shop.cart }
      | otherwise -> Right shop { cart = Map.insert sku (held - quantity) shop.cart }
  Checkout
    | Map.isEmpty shop.cart -> Left EmptyCart
    | otherwise -> Right (checkout shop)
  Restock sku quantity -> do
    product <- findProduct sku shop
    pure shop { inventory = Map.insert sku product { stock = product.stock + quantity } shop.inventory }

checkout :: Shop -> Shop
checkout shop = do
  let inventory = foldlWithIndex takeFromShelf shop.inventory shop.cart
  let total = foldrWithIndex (\sku quantity sum -> sum + quantity * priceOf sku inventory) 0 shop.cart
  shop
    { inventory = inventory
    , cart = Map.empty
    , revenue = shop.revenue + total
    , sold = foldlWithIndex (\sku sold quantity -> Map.insertWith (+) sku quantity sold) shop.sold shop.cart
    }
  where
  takeFromShelf sku inventory quantity = Map.update (\product -> Just product { stock = product.stock - quantity }) sku inventory

priceOf :: Int -> Map Int Product -> Int
priceOf sku inventory = fromMaybe 0 (Map.lookup sku inventory <#> _.price)

handle :: Shop -> Event -> Shop
handle shop event = case applyEvent event shop of
  Left problem -> shop { problems = Map.insertWith (+) (describe problem) 1 shop.problems }
  Right updated -> updated

openShop :: Shop
openShop =
  { inventory: Map.fromFoldable (Array.range 0 99 <#> \sku -> Tuple sku { price: sku `mod` 17 + 1, stock: 40 })
  , cart: Map.empty
  , sold: Map.empty
  , problems: Map.empty
  , revenue: 0
  }

eventAt :: Int -> Event
eventAt i = do
  let kind = (i * 7) `mod` 10
  let sku = (i * 13) `mod` 110
  let quantity = i `mod` 5 + 1
  if kind < 5 then AddToCart sku quantity
  else if kind < 8 then RemoveFromCart sku quantity
  else if kind < 9 then Checkout
  else Restock sku (quantity * 10)

summary :: Shop -> String
summary shop = Array.intercalate "\n"
  [ "  cart " <> show (Map.toUnfoldable shop.cart :: Array (Tuple Int Int))
  , "  revenue " <> show shop.revenue
  , "  problems " <> show (Map.toUnfoldable shop.problems :: Array (Tuple String Int))
  , "  sold " <> show (Map.size shop.sold) <> " " <> show (Map.lookup 7 shop.sold)
  , "  stock of 7 " <> show (Map.lookup 7 shop.inventory <#> _.stock)
  ]

report :: String -> Shop -> Effect Unit
report label shop = do
  log label
  log (summary shop)

main :: Effect Unit
main = do
  report "-- a few events" (foldl handle openShop (map eventAt (Array.range 1 12)))
  report "-- many events" (foldl handle openShop (map eventAt (Array.range 1 20000)))
  let first = foldl handle openShop (map eventAt (Array.range 1 500))
  report "-- on from a first day" (foldl handle first (map eventAt (Array.range 501 1000)))
