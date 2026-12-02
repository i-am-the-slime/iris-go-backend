module Indent where

import Prelude

indent :: Int -> String
indent 0 = ""
indent n = "  " <> indent (n - 1)

indentTwoBases :: Int -> String
indentTwoBases 0 = ""
indentTwoBases 1 = "  "
indentTwoBases n = "  " <> indentTwoBases (n - 1)
