module Prettier.Doc.Types
  ( Doc(..)
  , GroupId
  , PrintMode(..)
  , EndOfLine(..)
  , PrintOptions
  , defaultOptions
  ) where

import Prelude

import Data.Maybe (Maybe)

-- | Numeric identifier for named groups referenced by `IfBreak` and `IndentIfBreak`.
type GroupId = Int

-- | Layout mode used by the Wadler-Lindig / Prettier printer worklist.
data PrintMode
  = ModeFlat
  | ModeBreak

derive instance eqPrintMode :: Eq PrintMode

instance showPrintMode :: Show PrintMode where
  show ModeFlat = "ModeFlat"
  show ModeBreak = "ModeBreak"

-- | Line ending style emitted by `printDocToString`.
data EndOfLine
  = EolLF
  | EolCRLF
  | EolCR

derive instance eqEndOfLine :: Eq EndOfLine

instance showEndOfLine :: Show EndOfLine where
  show EolLF = "EolLF"
  show EolCRLF = "EolCRLF"
  show EolCR = "EolCR"

-- | Options controlling `printDocToString` layout and indentation.
type PrintOptions =
  { printWidth :: Int
  , tabWidth :: Int
  , useTabs :: Boolean
  , endOfLine :: EndOfLine
  }

defaultOptions :: PrintOptions
defaultOptions =
  { printWidth: 80
  , tabWidth: 2
  , useTabs: false
  , endOfLine: EolLF
  }

-- | Full Prettier Doc IR representation.
-- |
-- | Positional constructor fields avoid extra boxed record allocations on
-- | native backends (Go, Rust, PHP, Python, JS) while preserving every
-- | Prettier Doc command faithfully:
-- |   - `Text`, `Empty`, `Concat`
-- |   - `Line`, `Softline`, `Hardline`, `HardlineNoBreak`, `LiteralLine`, `LiteralLineNoBreak`
-- |   - `Group`, `ConditionalGroup`
-- |   - `Indent`, `AlignSpaces`, `AlignString`, `Dedent`, `DedentToRoot`, `MarkAsRoot`
-- |   - `IfBreak`, `IndentIfBreak`
-- |   - `Fill`
-- |   - `LineSuffix`, `LineSuffixBoundary`
-- |   - `Trim`, `BreakParent`, `Label`
data Doc
  = Empty
  | Text String
  | Concat (Array Doc)
  | Line
  | Softline
  | Hardline
  | HardlineNoBreak
  | LiteralLine
  | LiteralLineNoBreak
  | BreakParent
  | Trim
  | LineSuffixBoundary
  | Group (Maybe GroupId) Boolean Doc
  | ConditionalGroup (Maybe GroupId) Boolean (Array Doc)
  | Indent Doc
  | AlignSpaces Int Doc
  | AlignString String Doc
  | Dedent Doc
  | DedentToRoot Doc
  | MarkAsRoot Doc
  | IfBreak (Maybe GroupId) Doc Doc
  | IndentIfBreak GroupId Boolean Doc
  | Fill (Array Doc)
  | LineSuffix Doc
  | Label String Doc

derive instance eqDoc :: Eq Doc
