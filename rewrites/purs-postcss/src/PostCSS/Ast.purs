module PostCSS.Ast
  ( Position
  , SourceRange
  , CssSyntaxError(..)
  , RawValue(..)
  , Root
  , Node(..)
  , bitBefore
  , bitBetween
  , bitAfter
  , bitSemicolon
  , bitOwnSemicolon
  , bitAfterName
  , bitImportant
  , bitLeft
  , bitRight
  , bitIndent
  , hasFlag
  , setFlag
  , clearFlag
  , mkRoot
  , mkRule
  , mkAtRule
  , mkDecl
  , mkComment
  , formatSyntaxError
  ) where

import Prelude

import Data.Int.Bits ((.&.), (.|.), complement)
import Data.Maybe (Maybe(..))

type Position =
  { line :: Int
  , column :: Int
  , offset :: Int
  }

type SourceRange =
  { start :: Position
  , end :: Position
  }

newtype CssSyntaxError = CssSyntaxError
  { reason :: String
  , line :: Int
  , column :: Int
  , offset :: Int
  , endLine :: Maybe Int
  , endColumn :: Maybe Int
  , endOffset :: Maybe Int
  }

derive instance eqCssSyntaxError :: Eq CssSyntaxError

instance showCssSyntaxError :: Show CssSyntaxError where
  show = formatSyntaxError

formatSyntaxError :: CssSyntaxError -> String
formatSyntaxError (CssSyntaxError e) =
  "CssSyntaxError: " <> show e.line <> ":" <> show e.column <> ": " <> e.reason

-- Unboxed value/raw pair (used when comments appear inside selector/value/params).
data RawValue = RawValue String String

derive instance eqRawValue :: Eq RawValue

-- Bitmask flags recording which optional PostCSS `raws` properties are explicitly set.
-- When a bit is clear, the Stringifier falls back to PostCSS convention detection (rawCache).
bitBefore :: Int
bitBefore = 1

bitBetween :: Int
bitBetween = 2

bitAfter :: Int
bitAfter = 4

bitSemicolon :: Int
bitSemicolon = 8

bitOwnSemicolon :: Int
bitOwnSemicolon = 16

bitAfterName :: Int
bitAfterName = 32

bitImportant :: Int
bitImportant = 64

bitLeft :: Int
bitLeft = 128

bitRight :: Int
bitRight = 256

bitIndent :: Int
bitIndent = 512

hasFlag :: Int -> Int -> Boolean
hasFlag flags bit = (flags .&. bit) /= 0

setFlag :: Int -> Int -> Int
setFlag flags bit = flags .|. bit

clearFlag :: Int -> Int -> Int
clearFlag flags bit = flags .&. complement bit

type Root =
  { nodes :: Array Node
  , after :: String
  , semicolon :: Boolean
  , indent :: String
  , rawFlags :: Int
  , hasBOM :: Boolean
  , startOffset :: Int
  , endOffset :: Int
  }

-- Flat unboxed AST node constructors (single arena allocation in purust, single flat struct
-- in gopurs, single flat V8 object in purjs; eliminates nested Record allocations and boxing):
--   NodeRule selector nodes before between after semicolon ownSemicolon rawSelector rawFlags startOffset endOffset
--   NodeAtRule name params nodes before between afterName after semicolon rawParams rawFlags startOffset endOffset
--   NodeDecl prop value important before between rawImportant rawValue rawFlags startOffset endOffset
--   NodeComment text before left right rawFlags startOffset endOffset
data Node
  = NodeRule String (Array Node) String String String Boolean String (Maybe RawValue) Int Int Int
  | NodeAtRule String String (Maybe (Array Node)) String String String String Boolean (Maybe RawValue) Int Int Int
  | NodeDecl String String Boolean String String String (Maybe RawValue) Int Int Int
  | NodeComment String String String String Int Int Int

derive instance eqNode :: Eq Node

mkRoot :: Array Node -> Root
mkRoot nodes =
  { nodes
  , after: ""
  , semicolon: false
  , indent: ""
  , rawFlags: 0
  , hasBOM: false
  , startOffset: 0
  , endOffset: 0
  }

mkRule :: String -> Array Node -> Node
mkRule selector nodes =
  NodeRule selector nodes "" "" "" false "" Nothing 0 0 0

mkAtRule :: String -> String -> Maybe (Array Node) -> Node
mkAtRule name params nodes =
  NodeAtRule name params nodes "" "" "" "" false Nothing 0 0 0

mkDecl :: String -> String -> Boolean -> Node
mkDecl prop value important =
  NodeDecl prop value important "" "" "" Nothing 0 0 0

mkComment :: String -> Node
mkComment text =
  NodeComment text "" "" "" 0 0 0
