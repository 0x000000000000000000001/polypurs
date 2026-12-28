module Black
  ( module FormatExport
  , format
  , formatWith
  ) where

import Prelude

import Black.Format (FormatOptions, defaultOptions) as FormatExport
import Black.Format (FormatOptions, defaultOptions, formatModule)
import Black.Parser (parseModule)
import Black.Tokenizer (tokenize)
import Data.Either (Either(..))
import Data.String.CodeUnits as CU

-- | Format Python 3 source code using Black 25.11.0 default options (line_length=88).
format :: String -> Either String String
format = formatWith defaultOptions

-- | Format Python 3 source code with custom options.
formatWith :: FormatOptions -> String -> Either String String
formatWith opts src =
  if CU.length src == 0 then Right ""
  else do
    toks <- tokenize src
    mod <- parseModule toks
    let out = formatModule opts mod
    -- Black formats non-empty whitespace-only files to "\n", empty "" to ""
    if CU.length out == 0 then Right "\n"
    else Right out
