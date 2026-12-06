module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

newtype Sku = Sku String

derive newtype instance Eq Sku
derive newtype instance Show Sku

data Category = Tools | Garden

derive instance Eq Category

instance Show Category where
  show Tools = "Tools"
  show Garden = "Garden"

type Item = { sku :: Sku, name :: String, price :: Int, category :: Category }

data Action
  = Add Item
  | Restock Sku Int
  | Rename Sku String
  | Order { customer :: String, lines :: Array { sku :: Sku, quantity :: Int }, rush :: Boolean }
  | Note { text :: String, next :: Maybe Action }
  | Pay Int

derive instance Eq Action

data Shape
  = Circle { radius :: Number }
  | Rectangle { width :: Number, height :: Number }
  | Labelled String { width :: Number, height :: Number } Int

main :: Effect Unit
main = do
  log "-- a record's fields are read where the constructor is matched"
  log (show (actions <#> describe))
  log (show (actions <#> skuOf))
  log "-- a whole record leaves the constructor and is built again"
  log (show (Array.mapMaybe addedItem actions <#> showItem))
  log (show (Array.mapMaybe orderedLines actions <#> map _.quantity))
  log (show (actions <#> wholeNote))
  log "-- a record built elsewhere goes into the constructor field by field"
  log (show (Array.mapMaybe addedItem (Array.mapMaybe addedItem actions <#> cheaper <#> Add) <#> _.price))
  log (show (Add (cheaper sampleItem) == Add sampleItem { price = 450 }))
  log (show (actions == (actions <#> identity)))
  log (show (Array.length (Array.nubEq (actions <> actions))))
  log "-- guards see the record a pattern names"
  log (show (actions <#> rushed))
  log (show (actions <#> guardedLines))
  log "-- matches nested in records and records nested in matches"
  log (show (actions <#> noteDepth))
  log (show (foldl (\total shape -> total + area shape) 0.0 shapes))
  log (show (shapes <#> widthOf))
  where
  sampleItem = { sku: Sku "s-1", name: "hammer", price: 500, category: Tools }

actions :: Array Action
actions =
  [ Add { sku: Sku "s-1", name: "hammer", price: 500, category: Tools }
  , Restock (Sku "s-1") 4
  , Rename (Sku "s-2") "rake"
  , Order { customer: "ada", lines: [ { sku: Sku "s-1", quantity: 2 } ], rush: true }
  , Note { text: "first", next: Just (Note { text: "second", next: Just (Pay 3) }) }
  , Add (makeItem "s-2" "rake" 1200)
  , Order { customer: "bo", lines: [], rush: false }
  , Pay 7
  ]

makeItem :: String -> String -> Int -> Item
makeItem sku name price = { sku: Sku sku, name, price, category: Garden }

describe :: Action -> String
describe = case _ of
  Add { name, price } -> name <> " at " <> show price
  Restock sku quantity -> show sku <> " +" <> show quantity
  Rename _ name -> "now " <> name
  Order order -> order.customer <> " orders " <> show (Array.length order.lines)
  Note { text } -> "note " <> text
  Pay amount -> "pay " <> show amount

skuOf :: Action -> Maybe Sku
skuOf = case _ of
  Add item -> Just item.sku
  Restock sku _ -> Just sku
  Rename sku _ -> Just sku
  _ -> Nothing

addedItem :: Action -> Maybe Item
addedItem (Add item) = Just item
addedItem _ = Nothing

orderedLines :: Action -> Maybe (Array { sku :: Sku, quantity :: Int })
orderedLines (Order { lines }) = Just lines
orderedLines _ = Nothing

wholeNote :: Action -> String
wholeNote = case _ of
  Note note@{ text: "first" } -> showNote note
  Note note -> "other " <> note.text
  _ -> "-"
  where
  showNote note = note.text <> (if note.next == Nothing then "" else " and more")

showItem :: Item -> String
showItem item = show item.sku <> " " <> item.name <> " " <> show item.price <> " " <> show item.category

cheaper :: Item -> Item
cheaper item = item { price = item.price - 50 }

rushed :: Action -> String
rushed = case _ of
  Order order
    | order.rush -> "rush for " <> order.customer
    | Array.null order.lines -> "empty for " <> order.customer
  Order _ -> "plain"
  Add item | Just name <- nonEmpty item.name -> name
  _ -> "-"
  where
  nonEmpty name = if name == "" then Nothing else Just name

guardedLines :: Action -> Int
guardedLines = case _ of
  Order { lines, rush } | rush, Just line <- Array.head lines -> line.quantity
  _ -> 0

noteDepth :: Action -> Int
noteDepth = case _ of
  Note { next: Just (Note { next: Just _ }) } -> 2
  Note { next: Just _ } -> 1
  Note _ -> 0
  _ -> -1

shapes :: Array Shape
shapes = [ Circle { radius: 1.0 }, Rectangle { width: 2.0, height: 3.0 }, Labelled "box" { width: 1.5, height: 2.0 } 4 ]

area :: Shape -> Number
area = case _ of
  Circle { radius } -> 3.0 * radius * radius
  Rectangle box -> box.width * box.height
  Labelled _ box copies -> box.width * box.height * toNumber copies
  where
  toNumber n = if n == 0 then 0.0 else 1.0 + toNumber (n - 1)

widthOf :: Shape -> Number
widthOf = case _ of
  Circle circle -> circle.radius * 2.0
  Rectangle { width } -> width
  Labelled _ { width } _ -> width
