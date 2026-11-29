module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.HashMap (HashMap)
import Data.HashMap as HashMap
import Data.Maybe (fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (logShow)

type Book = { balances :: HashMap String Int, refused :: Int }

data Entry = Pay String Int | Take String Int | Move String String Int

main :: Effect Unit
main = do
  let opened = foldl book { balances: HashMap.empty, refused: 0 } (Array.take 12 entries)
  let closed = foldl book opened (Array.drop 12 entries)
  let audited = foldl audit { current: { balances: HashMap.empty, refused: 0 }, refusals: [] } entries
  logShow (entriesOf opened.balances)
  logShow opened.refused
  logShow (entriesOf closed.balances)
  logShow closed.refused
  logShow (entriesOf audited.current.balances)
  logShow (audited.refusals <#> entriesOf)
  where
  entries = Array.range 1 30 <#> \n -> case n `mod` 3 of
    0 -> Pay (name n) (n * 7 `mod` 50)
    1 -> Take (name (n + 1)) (n * 5 `mod` 40)
    _ -> Move (name n) (name (n + 2)) (n `mod` 20)
  name n = "account " <> show (n `mod` 4)
  entriesOf balances = Array.sort (HashMap.toArrayBy (/\) balances) :: Array (String /\ Int)

-- | Books an entry, unless the money for it isn't there.
book :: Book -> Entry -> Book
book state entry = case entry of
  Pay who cents -> credit who cents state
  Take who cents
    | balanceOf who state < cents -> refused
    | otherwise -> credit who (negate cents) state
  Move from to cents
    | balanceOf from state < cents -> refused
    | otherwise -> state # credit from (negate cents) # credit to cents
  where
  refused = state { refused = state.refused + 1 }

balanceOf :: String -> Book -> Int
balanceOf who state = fromMaybe 0 (HashMap.lookup who state.balances)

credit :: String -> Int -> Book -> Book
credit who cents state = state { balances = HashMap.insert who (balanceOf who state + cents) state.balances }

type Audit = { current :: Book, refusals :: Array (HashMap String Int) }

-- | Books an entry the way `book` does, and keeps the balances as they were before each refusal.
audit :: Audit -> Entry -> Audit
audit { current, refusals } entry = case entry of
  Take who cents | balanceOf who current < cents -> refuse
  Move from _ cents | balanceOf from current < cents -> refuse
  Pay who cents -> { current: credit who cents current, refusals }
  Take who cents -> { current: credit who (negate cents) current, refusals }
  Move from to cents -> { current: current # credit from (negate cents) # credit to cents, refusals }
  where
  refuse = { current: current { refused = current.refused + 1 }, refusals: Array.snoc refusals current.balances }
