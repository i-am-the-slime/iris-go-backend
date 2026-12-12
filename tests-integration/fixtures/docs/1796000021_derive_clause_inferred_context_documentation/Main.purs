module Main where

import Display (class Display)

-- | A newtype whose attached derive clause infers its instance context.
newtype Label a = Label a
  derive newtype (Display)
