module Pygments.Formatters.Ansi
  ( AnsiOptions
  , defaultAnsiOptions
  , formatAnsi
  , formatAnsiDefault
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Pygments.Engine (toCodeArray)
import Pygments.Token (Token, tokToId, tokenCount)

type AnsiOptions =
  { linenos :: Boolean
  }

defaultAnsiOptions :: AnsiOptions
defaultAnsiOptions =
  { linenos: false
  }

-- | Exact Pygments 2.21.1 Terminal256Formatter (DefaultStyle) SGR escape pairs indexed by tokId.
ansiStyleTable :: Array (Tuple String String)
ansiStyleTable =
  let
    none = Tuple "" ""
    c28b = Tuple "\x1b[38;5;28;01m" "\x1b[39;00m"
    c28 = Tuple "\x1b[38;5;28m" "\x1b[39m"
    c125 = Tuple "\x1b[38;5;125m" "\x1b[39m"
    c64 = Tuple "\x1b[38;5;64m" "\x1b[39m"
    c21b = Tuple "\x1b[38;5;21;01m" "\x1b[39;00m"
    c21 = Tuple "\x1b[38;5;21m" "\x1b[39m"
    c88 = Tuple "\x1b[38;5;88m" "\x1b[39m"
    c129 = Tuple "\x1b[38;5;129m" "\x1b[39m"
    c129b = Tuple "\x1b[38;5;129;01m" "\x1b[39;00m"
    c242b = Tuple "\x1b[38;5;242;01m" "\x1b[39;00m"
    c242 = Tuple "\x1b[38;5;242m" "\x1b[39m"
    c167b = Tuple "\x1b[38;5;167;01m" "\x1b[39;00m"
    c100 = Tuple "\x1b[38;5;100m" "\x1b[39m"
    c18 = Tuple "\x1b[38;5;18m" "\x1b[39m"
    c18b = Tuple "\x1b[38;5;18;01m" "\x1b[39;00m"
    c124 = Tuple "\x1b[38;5;124m" "\x1b[39m"
    c124i = Tuple "\x1b[38;5;124;03m" "\x1b[39;00m"
    c130b = Tuple "\x1b[38;5;130;01m" "\x1b[39;00m"
    c130 = Tuple "\x1b[38;5;130m" "\x1b[39m"
    c132b = Tuple "\x1b[38;5;132;01m" "\x1b[39;00m"
    c132 = Tuple "\x1b[38;5;132m" "\x1b[39m"
    c241 = Tuple "\x1b[38;5;241m" "\x1b[39m"
    c66i = Tuple "\x1b[38;5;66;03m" "\x1b[39;00m"
    c250 = Tuple "\x1b[38;5;250m" "\x1b[39m"
    c160 = Tuple "\x1b[38;5;160m" "\x1b[39m"
    c90b = Tuple "\x1b[38;5;90;01m" "\x1b[39;00m"
    c26 = Tuple "\x1b[38;5;26m" "\x1b[39m"
    emph = Tuple "\x1b[03m" "\x1b[00m"
    strong = Tuple "\x1b[01m" "\x1b[00m"
    emphStrong = Tuple "\x1b[01;03m" "\x1b[00m"
  in
    [ none -- 0 Token
    , none -- 1 Text
    , c250 -- 2 Whitespace
    , none -- 3 Escape
    , none -- 4 Error (border only in default style -> no ansi code)
    , none -- 5 Other
    , c28b -- 6 Keyword
    , c28b -- 7 Keyword.Constant
    , c28b -- 8 Keyword.Declaration
    , c28b -- 9 Keyword.Namespace
    , c28 -- 10 Keyword.Pseudo
    , c28b -- 11 Keyword.Reserved
    , c125 -- 12 Keyword.Type
    , none -- 13 Name
    , c64 -- 14 Name.Attribute
    , c28 -- 15 Name.Builtin
    , c28 -- 16 Name.Builtin.Pseudo
    , c21b -- 17 Name.Class
    , c88 -- 18 Name.Constant
    , c129 -- 19 Name.Decorator
    , c242b -- 20 Name.Entity
    , c167b -- 21 Name.Exception
    , c21 -- 22 Name.Function
    , c21 -- 23 Name.Function.Magic
    , none -- 24 Name.Property
    , c100 -- 25 Name.Label
    , c21b -- 26 Name.Namespace
    , none -- 27 Name.Other
    , c28b -- 28 Name.Tag
    , c18 -- 29 Name.Variable
    , c18 -- 30 Name.Variable.Class
    , c18 -- 31 Name.Variable.Global
    , c18 -- 32 Name.Variable.Instance
    , c18 -- 33 Name.Variable.Magic
    , none -- 34 Literal
    , none -- 35 Literal.Date
    , c124 -- 36 String
    , c124 -- 37 String.Affix
    , c124 -- 38 String.Backtick
    , c124 -- 39 String.Char
    , c124 -- 40 String.Delimiter
    , c124i -- 41 String.Doc
    , c124 -- 42 String.Double
    , c130b -- 43 String.Escape
    , c124 -- 44 String.Heredoc
    , c132b -- 45 String.Interpol
    , c28 -- 46 String.Other
    , c132 -- 47 String.Regex
    , c124 -- 48 String.Single
    , c18 -- 49 String.Symbol
    , c241 -- 50 Number
    , c241 -- 51 Number.Bin
    , c241 -- 52 Number.Float
    , c241 -- 53 Number.Hex
    , c241 -- 54 Number.Integer
    , c241 -- 55 Number.Integer.Long
    , c241 -- 56 Number.Oct
    , c241 -- 57 Operator
    , c129b -- 58 Operator.Word
    , none -- 59 Punctuation
    , none -- 60 Punctuation.Marker
    , c66i -- 61 Comment
    , c66i -- 62 Comment.Hashbang
    , c66i -- 63 Comment.Multiline
    , c130 -- 64 Comment.Preproc
    , c66i -- 65 Comment.PreprocFile
    , c66i -- 66 Comment.Single
    , c66i -- 67 Comment.Special
    , none -- 68 Generic
    , c124 -- 69 Generic.Deleted
    , emph -- 70 Generic.Emph
    , c160 -- 71 Generic.Error
    , c18b -- 72 Generic.Heading
    , c28 -- 73 Generic.Inserted
    , c242 -- 74 Generic.Output
    , c18b -- 75 Generic.Prompt
    , strong -- 76 Generic.Strong
    , c90b -- 77 Generic.Subheading
    , emphStrong -- 78 Generic.EmphStrong
    , c26 -- 79 Generic.Traceback
    ]

formatAnsiDefault :: Array Token -> String
formatAnsiDefault = formatAnsi defaultAnsiOptions

-- | Format tokens to 256-color ANSI SGR escape sequences matching Pygments Terminal256Formatter.
formatAnsi :: AnsiOptions -> Array Token -> String
formatAnsi opts tokens =
  let len = Array.length tokens
  in
    ST.run do
      out <- STArray.new
      linenoRef <- STRef.new 0
      when opts.linenos do
        _ <- STRef.write 1 linenoRef
        void (STArray.push "0001: " out)
      ST.for 0 len \idx -> do
        let tok = unsafePartial (Array.unsafeIndex tokens idx)
        let val = tok.value
        let vlen = CU.length val
        when (vlen > 0) do
          let tid = tokToId tok.tokenType
          let
            Tuple on off =
              if tid >= 0 && tid < tokenCount then unsafePartial (Array.unsafeIndex ansiStyleTable tid)
              else Tuple "" ""
          let codes = toCodeArray val
          segStartRef <- STRef.new 0
          ST.for 0 vlen \i -> do
            let c = unsafePartial (Array.unsafeIndex codes i)
            when (c == 0x0A) do
              segStart <- STRef.read segStartRef
              when (i > segStart) do
                when (on /= "") (void (STArray.push on out))
                _ <- STArray.push (CU.slice segStart i val) out
                when (off /= "") (void (STArray.push off out))
              if opts.linenos then do
                ln <- STRef.modify (_ + 1) linenoRef
                void (STArray.push ("\n" <> pad4 ln <> ": ") out)
              else
                void (STArray.push "\n" out)
              void (STRef.write (i + 1) segStartRef)
          segStart <- STRef.read segStartRef
          when (vlen > segStart) do
            when (on /= "") (void (STArray.push on out))
            _ <- STArray.push (if segStart == 0 then val else CU.slice segStart vlen val) out
            when (off /= "") (void (STArray.push off out))
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

pad4 :: Int -> String
pad4 n =
  let s = show n
  in
    case CU.length s of
      1 -> "000" <> s
      2 -> "00" <> s
      3 -> "0" <> s
      _ -> s
