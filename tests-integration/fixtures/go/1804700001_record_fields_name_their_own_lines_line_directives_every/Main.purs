module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (maximumBy, sum)
import Data.Function (on)
import Data.Maybe (Maybe, maybe)
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref as Ref

type Expense = { category :: Int, amount :: Int }

type Spent = { category :: Int, amount :: Int }

type Summary = { perCategory :: Array Spent, total :: Int, biggest :: Maybe Expense, count :: Int }

summarise :: Array Expense -> Summary
summarise expenses =
  { perCategory: Array.filter (_.amount >>> notEq 0) (spentOn <$> [ 1, 2, 3 ])
  , total: sum (_.amount <$> expenses)
  , biggest: maximumBy (compare `on` _.amount) expenses
  , count: Array.length expenses
  }
  where
  spentOn category = { category, amount: sum (_.amount <$> Array.filter (_.category >>> eq category) expenses) }

report :: Summary -> String
report { perCategory, total, biggest, count } =
  show (Array.length perCategory) <> " " <> show total <> " " <> maybe "-" (show <<< _.amount) biggest <> " " <> show count

main :: Effect Unit
main = do
  recorded <- Ref.new [ { category: 1, amount: 3 }, { category: 3, amount: 4 } ]
  expenses <- Ref.read recorded
  let summary = report (summarise expenses)
  when (summary /= "2 7 4 2") do
    throw ("the summary is " <> summary)
