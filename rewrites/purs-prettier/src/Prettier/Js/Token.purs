module Prettier.Js.Token
  ( CommentKind(..)
  , Comment
  , TokenKind(..)
  , Token
  , LexResult
  ) where

import Prelude

data CommentKind
  = LineComment
  | BlockComment

derive instance eqCommentKind :: Eq CommentKind

type Comment =
  { kind :: CommentKind
  , raw :: String
  , start :: Int
  , end :: Int
  , startLine :: Int
  , endLine :: Int
  , hasBlankLineBefore :: Boolean
  }

data TokenKind
  = TkIdent String
  | TkNumber String
  | TkString String Char
  | TkTplNoSub String
  | TkTplHead String
  | TkTplMid String
  | TkTplTail String
  | TkLParen
  | TkRParen
  | TkLBrace
  | TkRBrace
  | TkLBracket
  | TkRBracket
  | TkSemi
  | TkComma
  | TkDot
  | TkEllipsis
  | TkOptChain
  | TkQuestion
  | TkColon
  | TkArrow
  | TkAssign
  | TkPlusAssign
  | TkMinusAssign
  | TkStarAssign
  | TkSlashAssign
  | TkModAssign
  | TkNullishAssign
  | TkAndAssign
  | TkOrAssign
  | TkEq
  | TkStrictEq
  | TkNeq
  | TkStrictNeq
  | TkLt
  | TkLte
  | TkGt
  | TkGte
  | TkPlus
  | TkMinus
  | TkStar
  | TkStarStar
  | TkSlash
  | TkPercent
  | TkPlusPlus
  | TkMinusMinus
  | TkAnd
  | TkOr
  | TkNullish
  | TkBitAnd
  | TkBitOr
  | TkBitXor
  | TkBitNot
  | TkBang
  | TkShl
  | TkShr
  | TkUShr
  | TkEof

derive instance eqTokenKind :: Eq TokenKind

type Token =
  { kind :: TokenKind
  , start :: Int
  , end :: Int
  , startLine :: Int
  , endLine :: Int
  , hadNewlineBefore :: Boolean
  , blankLineBefore :: Boolean
  }

type LexResult =
  { tokens :: Array Token
  , comments :: Array Comment
  }
