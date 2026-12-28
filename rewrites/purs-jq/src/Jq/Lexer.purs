module Jq.Lexer
  ( TokKind(..)
  , Token
  , tokenize
  , keywordName
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CP
import Data.Tuple (Tuple(..))

data TokKind
  = TokDot
  | TokDotDot
  | TokPipe
  | TokComma
  | TokSemi
  | TokColon
  | TokQuestion
  | TokLParen
  | TokRParen
  | TokLBracket
  | TokRBracket
  | TokLBrace
  | TokRBrace
  | TokPlus
  | TokMinus
  | TokStar
  | TokSlash
  | TokPercent
  | TokEqEq
  | TokNotEq
  | TokLt
  | TokLe
  | TokGt
  | TokGe
  | TokAlt           -- //
  | TokPatAlt        -- ?//
  | TokEq            -- =
  | TokPipeEq        -- |=
  | TokPlusEq        -- +=
  | TokMinusEq       -- -=
  | TokStarEq        -- *=
  | TokSlashEq       -- /=
  | TokPercentEq     -- %=
  | TokAltEq         -- //=
  | TokNum Number
  | TokStr String
  | TokStrStart
  | TokStrChunk String
  | TokInterpStart
  | TokInterpEnd
  | TokStrEnd
  | TokIdent String
  | TokVar String
  | TokFormat String
  | TokKwNull
  | TokKwTrue
  | TokKwFalse
  | TokKwIf
  | TokKwThen
  | TokKwElif
  | TokKwElse
  | TokKwEnd
  | TokKwAnd
  | TokKwOr
  | TokKwTry
  | TokKwCatch
  | TokKwAs
  | TokKwReduce
  | TokKwForeach
  | TokKwDef
  | TokKwLabel
  | TokKwBreak
  | TokEOF

derive instance eqTokKind :: Eq TokKind

type Token =
  { kind :: TokKind
  , pos :: Int
  , adjacent :: Boolean
  }

keywordName :: TokKind -> Maybe String
keywordName = case _ of
  TokKwNull -> Just "null"
  TokKwTrue -> Just "true"
  TokKwFalse -> Just "false"
  TokKwIf -> Just "if"
  TokKwThen -> Just "then"
  TokKwElif -> Just "elif"
  TokKwElse -> Just "else"
  TokKwEnd -> Just "end"
  TokKwAnd -> Just "and"
  TokKwOr -> Just "or"
  TokKwTry -> Just "try"
  TokKwCatch -> Just "catch"
  TokKwAs -> Just "as"
  TokKwReduce -> Just "reduce"
  TokKwForeach -> Just "foreach"
  TokKwDef -> Just "def"
  TokKwLabel -> Just "label"
  TokKwBreak -> Just "break"
  _ -> Nothing

type LexState =
  { i :: Int
  , acc :: List Token
  , interpStack :: List Int
  }

tokenize :: String -> Either String (Array Token)
tokenize input =
  let
    cps = CP.toCodePointArray input
    len = Array.length cps
  in
    tailRec (lexLoop cps len) { i: 0, acc: Nil, interpStack: Nil }

lexLoop :: Array CodePoint -> Int -> LexState -> Step LexState (Either String (Array Token))
lexLoop cps len st =
  let
    i0 = skipWsAndComments cps len st.i
    adj = i0 == st.i
  in
    if i0 >= len then
      case st.interpStack of
        Nil ->
          let
            eofTok = { kind: TokEOF, pos: i0, adjacent: adj }
          in
            Done (Right (Array.fromFoldable (List.reverse (Cons eofTok st.acc))))
        _ -> Done (Left "Unterminated string interpolation")
    else
      let
        c = codeAt cps i0
        c1 = codeAt cps (i0 + 1)
        c2 = codeAt cps (i0 + 2)
        emit kind nextI =
          Loop (st { i = nextI, acc = Cons { kind, pos: i0, adjacent: adj } st.acc })
      in
        case c of
          40 -> -- '('
            let
              newStack = case st.interpStack of
                Cons d rest -> Cons (d + 1) rest
                Nil -> Nil
            in
              Loop { i: i0 + 1, acc: Cons { kind: TokLParen, pos: i0, adjacent: adj } st.acc, interpStack: newStack }
          41 -> -- ')'
            case st.interpStack of
              Cons 0 rest ->
                let
                  acc1 = Cons { kind: TokInterpEnd, pos: i0, adjacent: adj } st.acc
                in
                  case lexStringTail cps len (i0 + 1) acc1 rest of
                    Left err -> Done (Left err)
                    Right st' -> Loop st'
              Cons d rest ->
                Loop { i: i0 + 1, acc: Cons { kind: TokRParen, pos: i0, adjacent: adj } st.acc, interpStack: Cons (d - 1) rest }
              Nil -> emit TokRParen (i0 + 1)
          91 -> emit TokLBracket (i0 + 1)
          93 -> emit TokRBracket (i0 + 1)
          123 -> emit TokLBrace (i0 + 1)
          125 -> emit TokRBrace (i0 + 1)
          44 -> emit TokComma (i0 + 1)
          59 -> emit TokSemi (i0 + 1)
          58 -> emit TokColon (i0 + 1)
          124 -> -- '|' or '|='
            if c1 == 61 then emit TokPipeEq (i0 + 2)
            else emit TokPipe (i0 + 1)
          63 -> -- '?' or '?//'
            if c1 == 47 && c2 == 47 then emit TokPatAlt (i0 + 3)
            else emit TokQuestion (i0 + 1)
          43 -> -- '+' or '+='
            if c1 == 61 then emit TokPlusEq (i0 + 2)
            else emit TokPlus (i0 + 1)
          45 -> -- '-' or '-='
            if c1 == 61 then emit TokMinusEq (i0 + 2)
            else emit TokMinus (i0 + 1)
          42 -> -- '*' or '*='
            if c1 == 61 then emit TokStarEq (i0 + 2)
            else emit TokStar (i0 + 1)
          47 -> -- '/', '/=', '//', '//='
            if c1 == 47 then
              if c2 == 61 then emit TokAltEq (i0 + 3)
              else emit TokAlt (i0 + 2)
            else if c1 == 61 then emit TokSlashEq (i0 + 2)
            else emit TokSlash (i0 + 1)
          37 -> -- '%' or '%='
            if c1 == 61 then emit TokPercentEq (i0 + 2)
            else emit TokPercent (i0 + 1)
          61 -> -- '=' or '=='
            if c1 == 61 then emit TokEqEq (i0 + 2)
            else emit TokEq (i0 + 1)
          33 -> -- '!='
            if c1 == 61 then emit TokNotEq (i0 + 2)
            else Done (Left ("Unexpected '!' at position " <> show i0))
          60 -> -- '<' or '<='
            if c1 == 61 then emit TokLe (i0 + 2)
            else emit TokLt (i0 + 1)
          62 -> -- '>' or '>='
            if c1 == 61 then emit TokGe (i0 + 2)
            else emit TokGt (i0 + 1)
          46 -> -- '.', '..', or '.digits'
            if c1 == 46 then emit TokDotDot (i0 + 2)
            else if isDigit c1 then
              case lexNumber cps len i0 true of
                Left err -> Done (Left err)
                Right (Tuple num nextI) -> emit (TokNum num) nextI
            else emit TokDot (i0 + 1)
          34 -> -- '"'
            case lexStringStart cps len i0 adj st.acc st.interpStack of
              Left err -> Done (Left err)
              Right st' -> Loop st'
          36 -> -- '$' variable
            let
              nameStart = i0 + 1
            in
              if isIdentStart (codeAt cps nameStart) then
                let
                  endI = scanIdent cps len (nameStart + 1)
                  name = CP.fromCodePointArray (Array.slice nameStart endI cps)
                in
                  emit (TokVar name) endI
              else Done (Left ("Expected variable name after '$' at position " <> show i0))
          64 -> -- '@' format string
            let
              nameStart = i0 + 1
            in
              if isIdentStart (codeAt cps nameStart) then
                let
                  endI = scanIdent cps len (nameStart + 1)
                  name = CP.fromCodePointArray (Array.slice nameStart endI cps)
                in
                  emit (TokFormat name) endI
              else Done (Left ("Expected format name after '@' at position " <> show i0))
          _ | isDigit c ->
              case lexNumber cps len i0 false of
                Left err -> Done (Left err)
                Right (Tuple num nextI) -> emit (TokNum num) nextI
            | isIdentStart c ->
              let
                endI = scanIdent cps len (i0 + 1)
                word = CP.fromCodePointArray (Array.slice i0 endI cps)
              in
                emit (classifyIdent word) endI
            | otherwise ->
              Done (Left ("Unexpected character in jq query at position " <> show i0))

classifyIdent :: String -> TokKind
classifyIdent = case _ of
  "null" -> TokKwNull
  "true" -> TokKwTrue
  "false" -> TokKwFalse
  "if" -> TokKwIf
  "then" -> TokKwThen
  "elif" -> TokKwElif
  "else" -> TokKwElse
  "end" -> TokKwEnd
  "and" -> TokKwAnd
  "or" -> TokKwOr
  "try" -> TokKwTry
  "catch" -> TokKwCatch
  "as" -> TokKwAs
  "reduce" -> TokKwReduce
  "foreach" -> TokKwForeach
  "def" -> TokKwDef
  "label" -> TokKwLabel
  "break" -> TokKwBreak
  s -> TokIdent s

skipWsAndComments :: Array CodePoint -> Int -> Int -> Int
skipWsAndComments cps len start = tailRec go start
  where
  go i
    | i >= len = Done i
    | otherwise = case codeAt cps i of
        32 -> Loop (i + 1)
        9 -> Loop (i + 1)
        10 -> Loop (i + 1)
        13 -> Loop (i + 1)
        35 -> Loop (skipToNewline cps len (i + 1)) -- '#' comment
        _ -> Done i

skipToNewline :: Array CodePoint -> Int -> Int -> Int
skipToNewline cps len start = tailRec go start
  where
  go i
    | i >= len = Done i
    | codeAt cps i == 10 = Done (i + 1)
    | otherwise = Loop (i + 1)

lexNumber :: Array CodePoint -> Int -> Int -> Boolean -> Either String (Tuple Number Int)
lexNumber cps len start startsWithDot =
  let
    iAfterInt = if startsWithDot then start else scanDigits cps len start
    hasDot = codeAt cps iAfterInt == 46 && (startsWithDot || codeAt cps (iAfterInt + 1) /= 46)
    iAfterFrac =
      if hasDot then scanDigits cps len (iAfterInt + 1)
      else iAfterInt
    trailingDot = hasDot && iAfterFrac == iAfterInt + 1
    cExp = codeAt cps iAfterFrac
    iEndRes =
      if cExp == 101 || cExp == 69 then
        let
          i1 = iAfterFrac + 1
          cSign = codeAt cps i1
          i2 = if cSign == 43 || cSign == 45 then i1 + 1 else i1
        in
          if isDigit (codeAt cps i2) then Right (scanDigits cps len (i2 + 1))
          else Left ("Expected digit in number exponent at position " <> show i2)
      else Right iAfterFrac
  in
    case iEndRes of
      Left err -> Left err
      Right iEnd ->
        let
          raw = CP.fromCodePointArray (Array.slice start iEnd cps)
          mantPart = CP.fromCodePointArray (Array.slice start iAfterFrac cps)
          expPart = CP.fromCodePointArray (Array.slice iAfterFrac iEnd cps)
          mantNorm =
            let
              m1 = if startsWithDot then "0" <> mantPart else mantPart
            in
              if trailingDot then m1 <> "0" else m1
          norm = mantNorm <> expPart
        in
          case Number.fromString norm of
            Just n -> Right (Tuple n iEnd)
            Nothing -> Left ("Invalid number literal '" <> raw <> "' at position " <> show start)

-- | Lexes a string starting at '"' at `start`.
-- | Emits a single `TokStr` if there is no `\(`, or `TokStrStart` + chunks + `TokInterpStart`.
lexStringStart :: Array CodePoint -> Int -> Int -> Boolean -> List Token -> List Int -> Either String LexState
lexStringStart cps len start adj acc interpStack =
  case scanStringChunk cps len (start + 1) of
    Left err -> Left err
    Right (ChunkEnd str nextI) ->
      Right { i: nextI, acc: Cons { kind: TokStr str, pos: start, adjacent: adj } acc, interpStack }
    Right (ChunkInterp str nextI) ->
      let
        acc1 = Cons { kind: TokStrStart, pos: start, adjacent: adj } acc
        acc2 =
          if str == "" then acc1
          else Cons { kind: TokStrChunk str, pos: start + 1, adjacent: true } acc1
        acc3 = Cons { kind: TokInterpStart, pos: nextI - 2, adjacent: true } acc2
      in
        Right { i: nextI, acc: acc3, interpStack: Cons 0 interpStack }

-- | Resumes lexing a string right after the closing ')' of `\(...)`.
lexStringTail :: Array CodePoint -> Int -> Int -> List Token -> List Int -> Either String LexState
lexStringTail cps len start acc interpStack =
  case scanStringChunk cps len start of
    Left err -> Left err
    Right (ChunkEnd str nextI) ->
      let
        acc1 =
          if str == "" then acc
          else Cons { kind: TokStrChunk str, pos: start, adjacent: true } acc
        acc2 = Cons { kind: TokStrEnd, pos: nextI - 1, adjacent: true } acc1
      in
        Right { i: nextI, acc: acc2, interpStack }
    Right (ChunkInterp str nextI) ->
      let
        acc1 =
          if str == "" then acc
          else Cons { kind: TokStrChunk str, pos: start, adjacent: true } acc
        acc2 = Cons { kind: TokInterpStart, pos: nextI - 2, adjacent: true } acc1
      in
        Right { i: nextI, acc: acc2, interpStack: Cons 0 interpStack }

data ChunkResult
  = ChunkEnd String Int
  | ChunkInterp String Int

scanStringChunk :: Array CodePoint -> Int -> Int -> Either String ChunkResult
scanStringChunk cps len start = tailRec go { i: start, acc: Nil }
  where
  go st
    | st.i >= len = Done (Left ("Unterminated string literal at position " <> show start))
    | otherwise =
        let
          c = codeAt cps st.i
        in
          if c == 34 then -- '"'
            Done (Right (ChunkEnd (CP.fromCodePointArray (Array.fromFoldable (List.reverse st.acc))) (st.i + 1)))
          else if c == 92 then -- '\\'
            if st.i + 1 >= len then Done (Left ("Unterminated escape in string at position " <> show st.i))
            else if codeAt cps (st.i + 1) == 40 then -- '\(' interpolation
              Done (Right (ChunkInterp (CP.fromCodePointArray (Array.fromFoldable (List.reverse st.acc))) (st.i + 2)))
            else
              case parseJqEscape cps len (st.i + 1) of
                Left err -> Done (Left err)
                Right (Tuple cp nextI) -> Loop { i: nextI, acc: Cons cp st.acc }
          else
            case Array.index cps st.i of
              Nothing -> Done (Left "Unexpected EOF in string")
              Just cp -> Loop { i: st.i + 1, acc: Cons cp st.acc }

parseJqEscape :: Array CodePoint -> Int -> Int -> Either String (Tuple CodePoint Int)
parseJqEscape cps len i = case codeAt cps i of
  34 -> Right (Tuple (cpOf 34) (i + 1))
  92 -> Right (Tuple (cpOf 92) (i + 1))
  47 -> Right (Tuple (cpOf 47) (i + 1))
  98 -> Right (Tuple (cpOf 8) (i + 1))
  102 -> Right (Tuple (cpOf 12) (i + 1))
  110 -> Right (Tuple (cpOf 10) (i + 1))
  114 -> Right (Tuple (cpOf 13) (i + 1))
  116 -> Right (Tuple (cpOf 9) (i + 1))
  117 -> parseUnicodeEscape cps len (i + 1)
  _ -> Left ("Invalid escape sequence in string at position " <> show i)

parseUnicodeEscape :: Array CodePoint -> Int -> Int -> Either String (Tuple CodePoint Int)
parseUnicodeEscape cps len i =
  case parseHex4 cps len i of
    Left err -> Left err
    Right u1 ->
      let
        nextI = i + 4
      in
        if u1 >= 55296 && u1 <= 56319 then
          if nextI + 6 <= len && codeAt cps nextI == 92 && codeAt cps (nextI + 1) == 117 then
            case parseHex4 cps len (nextI + 2) of
              Left err -> Left err
              Right u2 ->
                if u2 >= 56320 && u2 <= 57343 then
                  Right (Tuple (cpOf (65536 + (u1 - 55296) * 1024 + (u2 - 56320))) (nextI + 6))
                else Right (Tuple (cpOf 65533) nextI)
          else Right (Tuple (cpOf 65533) nextI)
        else if u1 >= 56320 && u1 <= 57343 then
          Right (Tuple (cpOf 65533) nextI)
        else
          Right (Tuple (cpOf u1) nextI)

parseHex4 :: Array CodePoint -> Int -> Int -> Either String Int
parseHex4 cps len i =
  if i + 4 > len then Left ("Incomplete \\uXXXX escape at position " <> show i)
  else do
    d0 <- hexVal (codeAt cps i) i
    d1 <- hexVal (codeAt cps (i + 1)) (i + 1)
    d2 <- hexVal (codeAt cps (i + 2)) (i + 2)
    d3 <- hexVal (codeAt cps (i + 3)) (i + 3)
    Right (d0 * 4096 + d1 * 256 + d2 * 16 + d3)

hexVal :: Int -> Int -> Either String Int
hexVal c pos
  | c >= 48 && c <= 57 = Right (c - 48)
  | c >= 65 && c <= 70 = Right (c - 55)
  | c >= 97 && c <= 102 = Right (c - 87)
  | otherwise = Left ("Invalid hex digit at position " <> show pos)

scanDigits :: Array CodePoint -> Int -> Int -> Int
scanDigits cps len start = tailRec go start
  where
  go i
    | i >= len = Done i
    | isDigit (codeAt cps i) = Loop (i + 1)
    | otherwise = Done i

scanIdent :: Array CodePoint -> Int -> Int -> Int
scanIdent cps len start = tailRec go start
  where
  go i
    | i >= len = Done i
    | isIdentPart (codeAt cps i) = Loop (i + 1)
    | otherwise = Done i

codeAt :: Array CodePoint -> Int -> Int
codeAt cps i = case Array.index cps i of
  Nothing -> -1
  Just cp -> fromEnum cp

cpOf :: Int -> CodePoint
cpOf n = fromMaybe (CP.codePointFromChar ' ') (toEnum n)

isDigit :: Int -> Boolean
isDigit c = c >= 48 && c <= 57

isIdentStart :: Int -> Boolean
isIdentStart c = (c >= 65 && c <= 90) || (c >= 97 && c <= 122) || c == 95

isIdentPart :: Int -> Boolean
isIdentPart c = isIdentStart c || isDigit c
