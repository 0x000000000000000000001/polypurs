module Acorn.Tokenizer where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..))
import Data.String.CodePoints as CP
import Data.String.CodeUnits as SCU
import Partial.Unsafe (unsafePartial)
import Unsafe.Coerce (unsafeCoerce)
import Acorn.Ast
  ( ParseError
  , nkArrayExpression
  , nkArrayPattern
  , nkAssignmentExpression
  , nkAssignmentPattern
  , nkIdentifier
  , nkMemberExpression
  , nkObjectExpression
  , nkObjectPattern
  , nkProperty
  , nkRestElement
  , nkSpreadElement
  )
import Acorn.Token
  ( cwAs
  , cwAsync
  , cwConstructor
  , cwEsc
  , cwFrom
  , cwGet
  , cwLet
  , cwMeta
  , cwNone
  , cwOf
  , cwSet
  , cwStatic
  , cwTarget
  , hexVal
  , isDigit
  , isHexDigit
  , isIdentPart
  , isIdentStart
  , isLineTerminator
  , isNonAsciiSpace
  , tkAmp
  , tkAmpAmp
  , tkAmpAmpEq
  , tkAmpEq
  , tkArrow
  , tkAwait
  , tkBackQuote
  , tkBang
  , tkBangEq
  , tkBangEqEq
  , tkBigInt
  , tkBreak
  , tkCaret
  , tkCaretEq
  , tkCase
  , tkCatch
  , tkClass
  , tkColon
  , tkComma
  , tkConst
  , tkContinue
  , tkDebugger
  , tkDefault
  , tkDelete
  , tkDo
  , tkDot
  , tkEllipsis
  , tkElse
  , tkEof
  , tkEq
  , tkEqEq
  , tkEqEqEq
  , tkExport
  , tkExtends
  , tkFalse
  , tkFinally
  , tkFor
  , tkFunction
  , tkGt
  , tkGtEq
  , tkIdent
  , tkIf
  , tkImport
  , tkIn
  , tkInstanceof
  , tkLBrace
  , tkLBracket
  , tkLParen
  , tkLShift
  , tkLShiftEq
  , tkLt
  , tkLtEq
  , tkMinus
  , tkMinusEq
  , tkMinusMinus
  , tkNew
  , tkNull
  , tkNullish
  , tkNullishEq
  , tkNum
  , tkPercent
  , tkPercentEq
  , tkPipe
  , tkPipeEq
  , tkPipePipe
  , tkPipePipeEq
  , tkPlus
  , tkPlusEq
  , tkPlusPlus
  , tkPrivateId
  , tkQuestion
  , tkQuestionDot
  , tkRBrace
  , tkRBracket
  , tkRParen
  , tkRShift
  , tkRShiftEq
  , tkRegexp
  , tkReturn
  , tkSemi
  , tkSlash
  , tkSlashEq
  , tkStar
  , tkStarEq
  , tkStarStar
  , tkStarStarEq
  , tkStr
  , tkSuper
  , tkSwitch
  , tkThis
  , tkThrow
  , tkTilde
  , tkTrue
  , tkTry
  , tkTypeof
  , tkURShift
  , tkURShiftEq
  , tkVar
  , tkVoid
  , tkWhile
  , tkWith
  , tkYield
  )

-- Register indices inside flat `regs :: STArray r Int` (fixed size 28, zero STRef overhead!)
rPos :: Int
rPos = 0

rTokKind :: Int
rTokKind = 1

rTokStart :: Int
rTokStart = 2

rTokEnd :: Int
rTokEnd = 3

rTokExtra :: Int
rTokExtra = 4

rPrevEnd :: Int
rPrevEnd = 5

rHadNl :: Int
rHadNl = 6

rErrPos :: Int
rErrPos = 7

rMode :: Int
rMode = 8

rVal :: Int
rVal = 9

rFTop :: Int
rFTop = 10

rNodeCount :: Int
rNodeCount = 11

rInFn :: Int
rInFn = 12

rInAsync :: Int
rInAsync = 13

rInGen :: Int
rInGen = 14

rIsMod :: Int
rIsMod = 15

rChildrenLen :: Int
rChildrenLen = 16

rScratchLen :: Int
rScratchLen = 17

rAux :: Int
rAux = 18

rArg0 :: Int
rArg0 = 19

rArg1 :: Int
rArg1 = 20

rArg2 :: Int
rArg2 = 21

rErrCode :: Int
rErrCode = 22

rFCap :: Int
rFCap = 23

rScratchCap :: Int
rScratchCap = 24

rTmpIdx :: Int
rTmpIdx = 25

rLoopCur :: Int
rLoopCur = 26

rLoopFlags :: Int
rLoopFlags = 27

rLoopDone :: Int
rLoopDone = 28

rLoopTmp :: Int
rLoopTmp = 29

-- Integer error codes (decoded to String only on error -> zero String allocation on happy path)
eUnexpectedTok :: Int
eUnexpectedTok = 1

eUntermComment :: Int
eUntermComment = 2

eInvalidUnicode :: Int
eInvalidUnicode = 3

eInvalidNum :: Int
eInvalidNum = 4

eUntermStr :: Int
eUntermStr = 5

eInvalidPrivEsc :: Int
eInvalidPrivEsc = 6

eUnexpectedHash :: Int
eUnexpectedHash = 7

eUnexpectedChar :: Int
eUnexpectedChar = 8

eUntermRegex :: Int
eUntermRegex = 9

eInvalidRegexFlag :: Int
eInvalidRegexFlag = 10

eExpectedIdent :: Int
eExpectedIdent = 11

eExpectedStr :: Int
eExpectedStr = 12

eAssignRvalue :: Int
eAssignRvalue = 13

eExpectedFnName :: Int
eExpectedFnName = 14

eExpectedClsName :: Int
eExpectedClsName = 15

eUntermTpl :: Int
eUntermTpl = 16

eInvalidTplEsc :: Int
eInvalidTplEsc = 17

eUnexpectedRParen :: Int
eUnexpectedRParen = 18

eExpectedTarget :: Int
eExpectedTarget = 19

eExpectedMeta :: Int
eExpectedMeta = 20

eUnexpectedImport :: Int
eUnexpectedImport = 21

eTaggedOptChain :: Int
eTaggedOptChain = 22

eUnaryBeforeExp :: Int
eUnaryBeforeExp = 23

eNullishMix :: Int
eNullishMix = 24

eReturnOutside :: Int
eReturnOutside = 25

eThrowNewline :: Int
eThrowNewline = 26

eWithStrict :: Int
eWithStrict = 27

eImportScript :: Int
eImportScript = 28

eExportScript :: Int
eExportScript = 29

eInvalidForAwait :: Int
eInvalidForAwait = 30

eUnexpectedImportTok :: Int
eUnexpectedImportTok = 31

eForInAwait :: Int
eForInAwait = 32

eUnexpectedSwitch :: Int
eUnexpectedSwitch = 33

eMissingCatchFinally :: Int
eMissingCatchFinally = 34

eExpectedTplRBrace :: Int
eExpectedTplRBrace = 35

eUnexpectedParen :: Int
eUnexpectedParen = 36

eExpectedFrom :: Int
eExpectedFrom = 37

eExpectedAs :: Int
eExpectedAs = 38

eExpectedOf :: Int
eExpectedOf = 39

errMsgOf :: Int -> String
errMsgOf code = case code of
  1 -> "Unexpected token"
  2 -> "Unterminated comment"
  3 -> "Invalid Unicode escape sequence"
  4 -> "Invalid number"
  5 -> "Unterminated string constant"
  6 -> "Invalid private identifier escape"
  7 -> "Unexpected character '#'"
  8 -> "Unexpected character"
  9 -> "Unterminated regular expression"
  10 -> "Invalid regular expression flag"
  11 -> "Expected identifier"
  12 -> "Expected string literal"
  13 -> "Assigning to rvalue"
  14 -> "Expected function name"
  15 -> "Expected class name"
  16 -> "Unterminated template"
  17 -> "Invalid escape sequence in template"
  18 -> "Unexpected token ')'"
  19 -> "Expected 'target' after 'new.'"
  20 -> "Expected 'meta' after 'import.'"
  21 -> "Unexpected 'import'"
  22 -> "Tagged template expression cannot be used in optional chain"
  23 -> "Unary operator used immediately before exponentiation expression"
  24 -> "Cannot mix '??' with '&&' or '||'"
  25 -> "'return' outside of function"
  26 -> "Illegal newline after throw"
  27 -> "'with' in strict mode"
  28 -> "'import' may appear only with 'sourceType: module'"
  29 -> "'export' may appear only with 'sourceType: module'"
  30 -> "Invalid for-await loop"
  31 -> "Unexpected token in import"
  32 -> "for-in cannot be await"
  33 -> "Unexpected token in switch"
  34 -> "Missing catch or finally clause"
  35 -> "Expected '}' in template literal"
  36 -> "Unexpected token in parenthesized expression"
  37 -> "Expected 'from'"
  38 -> "Expected 'as'"
  39 -> "Expected 'of'"
  _ -> "Unexpected token"

-- Fast UTF-16 code unit array extraction:
-- Uses Data.String.CodePoints.toCodePointArray (a native fast intrinsic on all
-- three backends: purust Vec<i32>, gopurs []int64, purjs pre-allocated Array).
-- When Array.length cps == SCU.length src (all ASCII and BMP inputs), every code
-- point equals its UTF-16 code unit, so unsafeCoerce is a zero-copy O(1) view.
-- Inputs containing astral surrogate pairs fall back to exact UTF-16 extraction.
stringToCodeUnits :: String -> Array Int
stringToCodeUnits src =
  let
    n = SCU.length src
    cps = CP.toCodePointArray src
  in
    if Array.length cps == n then
      unsafeCoerce cps
    else
      ST.run do
        arr <- STArray.new
        iRef <- STRef.new 0
        ST.while
          ( do
              i <- STRef.read iRef
              pure (i < n)
          )
          ( do
              i <- STRef.read iRef
              let
                c = case SCU.charAt i src of
                  Just ch -> toCharCode ch
                  Nothing -> -1
              _ <- STArray.push c arr
              _ <- STRef.write (i + 1) iRef
              pure unit
          )
        STArray.unsafeFreeze arr

-- Unchecked UTF-16 code unit load (callers guard index < len for pre-loop slice BCE!)
cuAt :: Array Int -> Int -> Int
cuAt cu i = unsafePartial (Array.unsafeIndex cu i)

-- Pure zero-allocation keyword + contextual-keyword classifier over Array Int

match2 :: Array Int -> Int -> Int -> Int -> Boolean
match2 cu p c0 c1 =
  cuAt cu p == c0 && cuAt cu (p + 1) == c1

match3 :: Array Int -> Int -> Int -> Int -> Int -> Boolean
match3 cu p c0 c1 c2 =
  cuAt cu p == c0 && cuAt cu (p + 1) == c1 && cuAt cu (p + 2) == c2

match4 :: Array Int -> Int -> Int -> Int -> Int -> Int -> Boolean
match4 cu p c0 c1 c2 c3 =
  cuAt cu p == c0 && cuAt cu (p + 1) == c1 && cuAt cu (p + 2) == c2 && cuAt cu (p + 3) == c3

match5 :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Boolean
match5 cu p c0 c1 c2 c3 c4 =
  cuAt cu p == c0 && cuAt cu (p + 1) == c1 && cuAt cu (p + 2) == c2 && cuAt cu (p + 3) == c3 && cuAt cu (p + 4) == c4

packKw :: Int -> Int -> Int
packKw tk ex = (tk `shl` 4) .|. ex

classifyIdentKnown :: Array Int -> Int -> Int -> Int -> Int
classifyIdentKnown cu start n c0 = case n of
  2 -> case c0 of
    97 -> if cuAt cu (start + 1) == 115 then packKw tkIdent cwAs else packKw tkIdent cwNone
    100 -> if cuAt cu (start + 1) == 111 then packKw tkDo 0 else packKw tkIdent cwNone
    105 ->
      let c1 = cuAt cu (start + 1)
      in if c1 == 102 then packKw tkIf 0 else if c1 == 110 then packKw tkIn 0 else packKw tkIdent cwNone
    111 -> if cuAt cu (start + 1) == 102 then packKw tkIdent cwOf else packKw tkIdent cwNone
    _ -> packKw tkIdent cwNone
  3 -> case c0 of
    102 -> if match2 cu (start + 1) 111 114 then packKw tkFor 0 else packKw tkIdent cwNone
    103 -> if match2 cu (start + 1) 101 116 then packKw tkIdent cwGet else packKw tkIdent cwNone
    108 -> if match2 cu (start + 1) 101 116 then packKw tkIdent cwLet else packKw tkIdent cwNone
    110 -> if match2 cu (start + 1) 101 119 then packKw tkNew 0 else packKw tkIdent cwNone
    115 -> if match2 cu (start + 1) 101 116 then packKw tkIdent cwSet else packKw tkIdent cwNone
    116 -> if match2 cu (start + 1) 114 121 then packKw tkTry 0 else packKw tkIdent cwNone
    118 -> if match2 cu (start + 1) 97 114 then packKw tkVar 0 else packKw tkIdent cwNone
    _ -> packKw tkIdent cwNone
  4 -> case c0 of
    99 -> if match3 cu (start + 1) 97 115 101 then packKw tkCase 0 else packKw tkIdent cwNone
    101 -> if match3 cu (start + 1) 108 115 101 then packKw tkElse 0 else packKw tkIdent cwNone
    102 -> if match3 cu (start + 1) 114 111 109 then packKw tkIdent cwFrom else packKw tkIdent cwNone
    109 -> if match3 cu (start + 1) 101 116 97 then packKw tkIdent cwMeta else packKw tkIdent cwNone
    110 -> if match3 cu (start + 1) 117 108 108 then packKw tkNull 0 else packKw tkIdent cwNone
    116 ->
      let c1 = cuAt cu (start + 1)
      in if c1 == 104 then (if match2 cu (start + 2) 105 115 then packKw tkThis 0 else packKw tkIdent cwNone)
         else if c1 == 114 then (if match2 cu (start + 2) 117 101 then packKw tkTrue 0 else packKw tkIdent cwNone)
         else packKw tkIdent cwNone
    118 -> if match3 cu (start + 1) 111 105 100 then packKw tkVoid 0 else packKw tkIdent cwNone
    119 -> if match3 cu (start + 1) 105 116 104 then packKw tkWith 0 else packKw tkIdent cwNone
    _ -> packKw tkIdent cwNone
  5 -> case c0 of
    97 ->
      let c1 = cuAt cu (start + 1)
      in if c1 == 119 then (if match3 cu (start + 2) 97 105 116 then packKw tkAwait 0 else packKw tkIdent cwNone)
         else if c1 == 115 then (if match3 cu (start + 2) 121 110 99 then packKw tkIdent cwAsync else packKw tkIdent cwNone)
         else packKw tkIdent cwNone
    98 -> if match4 cu (start + 1) 114 101 97 107 then packKw tkBreak 0 else packKw tkIdent cwNone
    99 ->
      let c1 = cuAt cu (start + 1)
      in if c1 == 97 then (if match3 cu (start + 2) 116 99 104 then packKw tkCatch 0 else packKw tkIdent cwNone)
         else if c1 == 108 then (if match3 cu (start + 2) 97 115 115 then packKw tkClass 0 else packKw tkIdent cwNone)
         else if c1 == 111 then (if match3 cu (start + 2) 110 115 116 then packKw tkConst 0 else packKw tkIdent cwNone)
         else packKw tkIdent cwNone
    102 -> if match4 cu (start + 1) 97 108 115 101 then packKw tkFalse 0 else packKw tkIdent cwNone
    115 -> if match4 cu (start + 1) 117 112 101 114 then packKw tkSuper 0 else packKw tkIdent cwNone
    116 -> if match4 cu (start + 1) 104 114 111 119 then packKw tkThrow 0 else packKw tkIdent cwNone
    119 -> if match4 cu (start + 1) 104 105 108 101 then packKw tkWhile 0 else packKw tkIdent cwNone
    121 -> if match4 cu (start + 1) 105 101 108 100 then packKw tkYield 0 else packKw tkIdent cwNone
    _ -> packKw tkIdent cwNone
  6 -> case c0 of
    100 -> if match5 cu (start + 1) 101 108 101 116 101 then packKw tkDelete 0 else packKw tkIdent cwNone
    101 -> if match5 cu (start + 1) 120 112 111 114 116 then packKw tkExport 0 else packKw tkIdent cwNone
    105 -> if match5 cu (start + 1) 109 112 111 114 116 then packKw tkImport 0 else packKw tkIdent cwNone
    114 -> if match5 cu (start + 1) 101 116 117 114 110 then packKw tkReturn 0 else packKw tkIdent cwNone
    115 ->
      let c1 = cuAt cu (start + 1)
      in if c1 == 119 then (if match4 cu (start + 2) 105 116 99 104 then packKw tkSwitch 0 else packKw tkIdent cwNone)
         else if c1 == 116 then (if match4 cu (start + 2) 97 116 105 99 then packKw tkIdent cwStatic else packKw tkIdent cwNone)
         else packKw tkIdent cwNone
    116 ->
      let c1 = cuAt cu (start + 1)
      in if c1 == 121 then (if match4 cu (start + 2) 112 101 111 102 then packKw tkTypeof 0 else packKw tkIdent cwNone)
         else if c1 == 97 then (if match4 cu (start + 2) 114 103 101 116 then packKw tkIdent cwTarget else packKw tkIdent cwNone)
         else packKw tkIdent cwNone
    _ -> packKw tkIdent cwNone
  7 -> case c0 of
    100 -> if match5 cu (start + 1) 101 102 97 117 108 && cuAt cu (start + 6) == 116 then packKw tkDefault 0 else packKw tkIdent cwNone
    101 -> if match5 cu (start + 1) 120 116 101 110 100 && cuAt cu (start + 6) == 115 then packKw tkExtends 0 else packKw tkIdent cwNone
    102 -> if match5 cu (start + 1) 105 110 97 108 108 && cuAt cu (start + 6) == 121 then packKw tkFinally 0 else packKw tkIdent cwNone
    _ -> packKw tkIdent cwNone
  8 -> case c0 of
    99 -> if match5 cu (start + 1) 111 110 116 105 110 && match2 cu (start + 6) 117 101 then packKw tkContinue 0 else packKw tkIdent cwNone
    100 -> if match5 cu (start + 1) 101 98 117 103 103 && match2 cu (start + 6) 101 114 then packKw tkDebugger 0 else packKw tkIdent cwNone
    102 -> if match5 cu (start + 1) 117 110 99 116 105 && match2 cu (start + 6) 111 110 then packKw tkFunction 0 else packKw tkIdent cwNone
    _ -> packKw tkIdent cwNone
  10 ->
    if c0 == 105 && match5 cu (start + 1) 110 115 116 97 110 && match4 cu (start + 6) 99 101 111 102
    then packKw tkInstanceof 0
    else packKw tkIdent cwNone
  11 ->
    if c0 == 99 && match5 cu (start + 1) 111 110 115 116 114 && match5 cu (start + 6) 117 99 116 111 114
    then packKw tkIdent cwConstructor
    else packKw tkIdent cwNone
  _ -> packKw tkIdent cwNone

classifyIdent :: Array Int -> Int -> Int -> Int
classifyIdent cu start end =
  let n = end - start
  in if n < 2 || n > 11 then packKw tkIdent cwNone
     else
       let c0 = cuAt cu start
       in if c0 < 97 || c0 > 121 then packKw tkIdent cwNone
          else classifyIdentKnown cu start n c0

isConstructorSlice :: Array Int -> Int -> Int -> Boolean
isConstructorSlice cu a b =
  b - a == 11
    && cuAt cu a == 99
    && match5 cu (a + 1) 111 110 115 116 114
    && match5 cu (a + 6) 117 99 116 111 114

-- Pure scanning loops over Array Int (pre-loop slice BCE + raw array loads!)

skipLine :: Array Int -> Int -> Int -> Int
skipLine cu len p
  | p >= len = len
  | otherwise =
      let c = cuAt cu p
      in if isLineTerminator c then p
         else skipLine cu len (p + 1)

skipBlockComment :: Array Int -> Int -> Int -> Boolean -> Int
skipBlockComment cu len p nl
  | p + 1 >= len = -1
  | otherwise =
      let c = cuAt cu p
      in if c == 42 && cuAt cu (p + 1) == 47 then
           (p + 2) * 2 + (if nl then 1 else 0)
         else
           skipBlockComment cu len (p + 1) (nl || isLineTerminator c)

-- Pure ASCII whitespace fast loop (no comment/non-ASCII calls inside loop ->
-- unlocks pre-loop slice BCE get_unchecked in purust!).
skipSpaceAscii :: Array Int -> Int -> Int -> Boolean -> Int
skipSpaceAscii cu len p nl
  | p >= len = p * 2 + (if nl then 1 else 0)
  | otherwise =
      let c = cuAt cu p
      in if c == 32 || c == 9 || c == 11 || c == 12 then
           skipSpaceAscii cu len (p + 1) nl
         else if c == 10 || c == 13 then
           skipSpaceAscii cu len (p + 1) true
         else
           p * 2 + (if nl then 1 else 0)

skipSpace :: Array Int -> Int -> Int -> Boolean -> Int
skipSpace cu len p nl =
  let
    res0 = skipSpaceAscii cu len p nl
    p1 = res0 `zshr` 1
    nl1 = (res0 .&. 1) /= 0
  in
    if p1 >= len then res0
    else
      let c = cuAt cu p1
      in if c == 47 then
           if p1 + 1 < len then
             let nc = cuAt cu (p1 + 1)
             in if nc == 47 then
                  skipSpace cu len (skipLine cu len (p1 + 2)) nl1
                else if nc == 42 then
                  let res = skipBlockComment cu len (p1 + 2) false
                  in if res < 0 then -(p1 + 1)
                     else skipSpace cu len (res `zshr` 1) (nl1 || (res .&. 1) /= 0)
                else res0
           else res0
         else if c >= 0x80 && isNonAsciiSpace c then
           skipSpace cu len (p1 + 1) (nl1 || c == 0x2028 || c == 0x2029)
         else
           res0

scanUnicodeEscape :: Array Int -> Int -> Int -> Int
scanUnicodeEscape cu len p =
  if p + 1 >= len || cuAt cu (p + 1) /= 117 then -1
  else if p + 2 < len && cuAt cu (p + 2) == 123 then
    scanBraced (p + 3) 0 0
  else if p + 5 < len
    && isHexDigit (cuAt cu (p + 2))
    && isHexDigit (cuAt cu (p + 3))
    && isHexDigit (cuAt cu (p + 4))
    && isHexDigit (cuAt cu (p + 5))
  then p + 6
  else -1
  where
  scanBraced i acc cnt
    | i >= len = -1
    | otherwise =
        let c = cuAt cu i
        in if c == 125 then
             if cnt > 0 && acc <= 0x10FFFF then i + 1 else -1
           else if isHexDigit c then
             let acc' = acc * 16 + hexVal c
             in if acc' > 0x10FFFF then -1
                else scanBraced (i + 1) acc' (cnt + 1)
           else -1

-- Pure leaf ASCII identifier scanner (no inner calls -> unlocks pre-loop slice
-- BCE get_unchecked in purust, and folds A-Z/a-z via `c .|. 32`).
scanIdentAscii :: Array Int -> Int -> Int -> Int
scanIdentAscii cu len p
  | p >= len = p
  | otherwise =
      let
        c = cuAt cu p
        lc = c .|. 32
      in
        if (lc >= 97 && lc <= 122) || (c >= 48 && c <= 57) || c == 95 || c == 36 then
          scanIdentAscii cu len (p + 1)
        else
          p

scanIdentRest :: Array Int -> Int -> Int -> Boolean -> Int
scanIdentRest cu len p hasEsc =
  let p1 = scanIdentAscii cu len p
  in if p1 >= len then p1 * 2 + (if hasEsc then 1 else 0)
     else
       let c = cuAt cu p1
       in if c == 92 then
            let nxt = scanUnicodeEscape cu len p1
            in if nxt < 0 then -(p1 + 1)
               else scanIdentRest cu len nxt true
          else if c >= 0x80 && not (isNonAsciiSpace c) then
            scanIdentRest cu len (p1 + 1) hasEsc
          else
            p1 * 2 + (if hasEsc then 1 else 0)

scanRadixDigits :: Array Int -> Int -> Int -> Int -> Int
scanRadixDigits cu len start radix = go start false false
  where
  valid c
    | radix == 16 = isHexDigit c
    | radix == 2 = c == 48 || c == 49
    | radix == 8 = c >= 48 && c <= 55
    | otherwise = isDigit c
  go p sawDigit prevSep
    | p >= len = if sawDigit && not prevSep then p else -1
    | otherwise =
        let c = cuAt cu p
        in if valid c then go (p + 1) true false
           else if c == 95 then
             if sawDigit && not prevSep then go (p + 1) true true
             else -1
           else if sawDigit && not prevSep then p
           else -1

checkAfterNum :: Array Int -> Int -> Int -> Boolean -> Int
checkAfterNum cu len end isBig =
  if end < len then
    let c = cuAt cu end
    in if isIdentStart c || isDigit c then -(end + 1)
       else end * 2 + (if isBig then 1 else 0)
  else
    end * 2 + (if isBig then 1 else 0)

scanRadixLit :: Array Int -> Int -> Int -> Int -> Int -> Int
scanRadixLit cu len start radix bodyStart =
  let end = scanRadixDigits cu len bodyStart radix
  in if end < 0 then -(start + 1)
     else if end < len && cuAt cu end == 110 then checkAfterNum cu len (end + 1) true
     else checkAfterNum cu len end false

scanExponent :: Array Int -> Int -> Int -> Int
scanExponent cu len p =
  if p < len && (cuAt cu p == 101 || cuAt cu p == 69) then
    let
      p1 = p + 1
      p2 = if p1 < len && (cuAt cu p1 == 43 || cuAt cu p1 == 45) then p1 + 1 else p1
      expEnd = scanRadixDigits cu len p2 10
    in if expEnd < 0 then -(p + 1)
       else checkAfterNum cu len expEnd false
  else
    checkAfterNum cu len p false

scanDecimalAfterInt :: Array Int -> Int -> Int -> Boolean -> Int
scanDecimalAfterInt cu len p isZero =
  if p < len && cuAt cu p == 110 then
    checkAfterNum cu len (p + 1) true
  else if p < len && cuAt cu p == 46 then
    let p1 = p + 1
    in if p1 < len && isDigit (cuAt cu p1) then
         let fracEnd = scanRadixDigits cu len p1 10
         in if fracEnd < 0 then -(p1 + 1)
            else scanExponent cu len fracEnd
       else if p1 < len && cuAt cu p1 == 95 then -(p1 + 1)
       else scanExponent cu len p1
  else if isZero && p < len && cuAt cu p == 95 then
    -(p + 1)
  else
    scanExponent cu len p

scanNumber :: Array Int -> Int -> Int -> Int
scanNumber cu len start =
  let c0 = cuAt cu start
  in if c0 == 48 && start + 1 < len then
       let c1 = cuAt cu (start + 1)
       in if c1 == 120 || c1 == 88 then scanRadixLit cu len start 16 (start + 2)
          else if c1 == 98 || c1 == 66 then scanRadixLit cu len start 2 (start + 2)
          else if c1 == 111 || c1 == 79 then scanRadixLit cu len start 8 (start + 2)
          else if isDigit c1 then -(start + 1)
          else if c1 == 95 then -(start + 1)
          else scanDecimalAfterInt cu len (start + 1) true
     else if c0 == 46 then
       let fracEnd = scanRadixDigits cu len (start + 1) 10
       in if fracEnd < 0 then -(start + 1)
          else scanExponent cu len fracEnd
     else
       let intEnd = scanRadixDigits cu len start 10
       in if intEnd < 0 then -(start + 1)
          else scanDecimalAfterInt cu len intEnd false

scanString :: Array Int -> Int -> Int -> Int -> Int
scanString cu len start q = go (start + 1)
  where
  go p
    | p >= len = -(start + 1)
    | otherwise =
        let c = cuAt cu p
        in if c == q then p + 1
           else if c == 92 then
             if p + 1 >= len then -(start + 1)
             else
               let nc = cuAt cu (p + 1)
               in if nc == 13 && p + 2 < len && cuAt cu (p + 2) == 10 then
                    go (p + 3)
                  else if nc == 120 then
                    if p + 3 < len && isHexDigit (cuAt cu (p + 2)) && isHexDigit (cuAt cu (p + 3)) then
                      go (p + 4)
                    else -(p + 1)
                  else if nc == 117 then
                    let nxt = scanUnicodeEscape cu len p
                    in if nxt < 0 then -(p + 1) else go nxt
                  else
                    go (p + 2)
           else if c == 10 || c == 13 then
             -(start + 1)
           else
             go (p + 1)

-- Pure punctuator scanner returning `(tk `shl` 3) .|. advanceLen`, or negative tag:
--   -1: decimal starting with '.'
--   -2: '#' private identifier
--   -3: '\' unicode escape identifier
--   -4: non-ASCII identifier or unexpected character
packPunct :: Int -> Int -> Int
packPunct tk n = (tk `shl` 3) .|. n

scanPunctPure :: Array Int -> Int -> Int -> Int -> Int
scanPunctPure cu len p c = case c of
  46 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 >= 48 && c1 <= 57 then -1
         else if c1 == 46 && p + 2 < len && cuAt cu (p + 2) == 46 then packPunct tkEllipsis 3
         else packPunct tkDot 1
    else packPunct tkDot 1
  61 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 == 61 then
           if p + 2 < len && cuAt cu (p + 2) == 61 then packPunct tkEqEqEq 3
           else packPunct tkEqEq 2
         else if c1 == 62 then packPunct tkArrow 2
         else packPunct tkEq 1
    else packPunct tkEq 1
  43 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 == 43 then packPunct tkPlusPlus 2
         else if c1 == 61 then packPunct tkPlusEq 2
         else packPunct tkPlus 1
    else packPunct tkPlus 1
  45 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 == 45 then packPunct tkMinusMinus 2
         else if c1 == 61 then packPunct tkMinusEq 2
         else packPunct tkMinus 1
    else packPunct tkMinus 1
  33 ->
    if p + 1 < len && cuAt cu (p + 1) == 61 then
      if p + 2 < len && cuAt cu (p + 2) == 61 then packPunct tkBangEqEq 3
      else packPunct tkBangEq 2
    else packPunct tkBang 1
  63 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 == 46 && not (p + 2 < len && isDigit (cuAt cu (p + 2))) then packPunct tkQuestionDot 2
         else if c1 == 63 then
           if p + 2 < len && cuAt cu (p + 2) == 61 then packPunct tkNullishEq 3
           else packPunct tkNullish 2
         else packPunct tkQuestion 1
    else packPunct tkQuestion 1
  38 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 == 38 then
           if p + 2 < len && cuAt cu (p + 2) == 61 then packPunct tkAmpAmpEq 3
           else packPunct tkAmpAmp 2
         else if c1 == 61 then packPunct tkAmpEq 2
         else packPunct tkAmp 1
    else packPunct tkAmp 1
  124 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 == 124 then
           if p + 2 < len && cuAt cu (p + 2) == 61 then packPunct tkPipePipeEq 3
           else packPunct tkPipePipe 2
         else if c1 == 61 then packPunct tkPipeEq 2
         else packPunct tkPipe 1
    else packPunct tkPipe 1
  60 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 == 60 then
           if p + 2 < len && cuAt cu (p + 2) == 61 then packPunct tkLShiftEq 3
           else packPunct tkLShift 2
         else if c1 == 61 then packPunct tkLtEq 2
         else packPunct tkLt 1
    else packPunct tkLt 1
  62 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 == 62 then
           if p + 2 < len then
             let c2 = cuAt cu (p + 2)
             in if c2 == 62 then
                  if p + 3 < len && cuAt cu (p + 3) == 61 then packPunct tkURShiftEq 4
                  else packPunct tkURShift 3
                else if c2 == 61 then packPunct tkRShiftEq 3
                else packPunct tkRShift 2
           else packPunct tkRShift 2
         else if c1 == 61 then packPunct tkGtEq 2
         else packPunct tkGt 1
    else packPunct tkGt 1
  42 ->
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if c1 == 42 then
           if p + 2 < len && cuAt cu (p + 2) == 61 then packPunct tkStarStarEq 3
           else packPunct tkStarStar 2
         else if c1 == 61 then packPunct tkStarEq 2
         else packPunct tkStar 1
    else packPunct tkStar 1
  47 ->
    if p + 1 < len && cuAt cu (p + 1) == 61 then packPunct tkSlashEq 2
    else packPunct tkSlash 1
  37 ->
    if p + 1 < len && cuAt cu (p + 1) == 61 then packPunct tkPercentEq 2
    else packPunct tkPercent 1
  94 ->
    if p + 1 < len && cuAt cu (p + 1) == 61 then packPunct tkCaretEq 2
    else packPunct tkCaret 1
  123 -> packPunct tkLBrace 1
  125 -> packPunct tkRBrace 1
  40 -> packPunct tkLParen 1
  41 -> packPunct tkRParen 1
  91 -> packPunct tkLBracket 1
  93 -> packPunct tkRBracket 1
  59 -> packPunct tkSemi 1
  44 -> packPunct tkComma 1
  58 -> packPunct tkColon 1
  126 -> packPunct tkTilde 1
  96 -> packPunct tkBackQuote 1
  35 -> -2
  92 -> -3
  _ -> -4

scanRegexpBody :: Array Int -> Int -> Int -> Boolean -> Int
scanRegexpBody cu len p inClass
  | p >= len = -1
  | otherwise =
      let c = cuAt cu p
      in if isLineTerminator c then -1
         else if c == 92 then
           if p + 1 >= len || isLineTerminator (cuAt cu (p + 1)) then -1
           else scanRegexpBody cu len (p + 2) inClass
         else if inClass then
           scanRegexpBody cu len (p + 1) (c /= 93)
         else if c == 91 then
           scanRegexpBody cu len (p + 1) true
         else if c == 47 then
           p
         else
           scanRegexpBody cu len (p + 1) false

regexpFlagBit :: Int -> Int
regexpFlagBit c = case c of
  100 -> 1
  103 -> 2
  105 -> 4
  109 -> 8
  115 -> 16
  117 -> 32
  118 -> 64
  121 -> 128
  _ -> 0

scanRegexpFlags :: Array Int -> Int -> Int -> Int -> Int
scanRegexpFlags cu len p seen
  | p >= len = p
  | otherwise =
      let c = cuAt cu p
      in if isIdentPart c then
           let b = regexpFlagBit c
           in if b == 0 || (seen .&. b) /= 0 then -1
              else scanRegexpFlags cu len (p + 1) (seen .|. b)
         else p

scanTemplateChunk :: Array Int -> Int -> Int -> Int
scanTemplateChunk cu len start = go start
  where
  go p
    | p >= len = -1
    | otherwise =
        let c = cuAt cu p
        in if c == 96 then
             p * 2 + 1
           else if c == 36 && p + 1 < len && cuAt cu (p + 1) == 123 then
             p * 2
           else if c == 92 then
             if p + 1 >= len then -1
             else if cuAt cu (p + 1) == 13 && p + 2 < len && cuAt cu (p + 2) == 10 then
               go (p + 3)
             else
               go (p + 2)
           else
             go (p + 1)

validateTemplateChunkEscapes :: Array Int -> Int -> Int -> Boolean
validateTemplateChunkEscapes cu start end = go start
  where
  go i
    | i >= end = true
    | cuAt cu i /= 92 = go (i + 1)
    | i + 1 >= end = false
    | otherwise =
        let nc = cuAt cu (i + 1)
        in if nc == 120 then
             if i + 3 < end && isHexDigit (cuAt cu (i + 2)) && isHexDigit (cuAt cu (i + 3)) then
               go (i + 4)
             else false
           else if nc == 117 then
             let nxt = scanUnicodeEscape cu end i
             in if nxt < 0 then false else go nxt
           else if nc == 48 then
             if i + 2 < end && isDigit (cuAt cu (i + 2)) then false
             else go (i + 2)
           else if nc >= 49 && nc <= 57 then
             false
           else if nc == 13 && i + 2 < end && cuAt cu (i + 2) == 10 then
             go (i + 3)
           else
             go (i + 2)

-- Returns `cEnd * 2 + isTail` on success, `-1` on unterminated, `-2` on invalid escape.
readTplChunk :: Array Int -> Int -> Int -> Boolean -> Int
readTplChunk cu len cStart isTagged =
  let res = scanTemplateChunk cu len cStart
  in if res < 0 then -1
     else
       let cEnd = res `zshr` 1
       in if not isTagged && not (validateTemplateChunkEscapes cu cStart cEnd) then -2
          else res

-- ============================================================================
-- Low-level STArray workers (ordered bottom-up so purust emits __st on pass 1!)
-- ============================================================================

getReg :: forall r. STArray r Int -> Int -> ST.ST r Int
getReg regs idx = unsafePartial (STArrayP.peek idx regs)

setReg :: forall r. STArray r Int -> Int -> Int -> ST.ST r Unit
setReg regs idx v = void (unsafePartial (STArrayP.poke idx v regs))

getNode :: forall r. STArray r Int -> Int -> ST.ST r Int
getNode nodes idx = unsafePartial (STArrayP.peek idx nodes)

setNode :: forall r. STArray r Int -> Int -> Int -> ST.ST r Unit
setNode nodes idx v = void (unsafePartial (STArrayP.poke idx v nodes))

getChild :: forall r. STArray r Int -> Int -> ST.ST r Int
getChild children idx = unsafePartial (STArrayP.peek idx children)

getScratch :: forall r. STArray r Int -> Int -> ST.ST r Int
getScratch scratch idx = unsafePartial (STArrayP.peek idx scratch)

setErr :: forall r. STArray r Int -> Int -> Int -> ST.ST r Unit
setErr regs p code = do
  ep <- unsafePartial (STArrayP.peek rErrPos regs)
  if ep < 0 then do
    _ <- unsafePartial (STArrayP.poke rErrPos p regs)
    _ <- unsafePartial (STArrayP.poke rErrCode code regs)
    _ <- unsafePartial (STArrayP.poke rTokKind tkEof regs)
    _ <- unsafePartial (STArrayP.poke rTokEnd (-1) regs)
    void (unsafePartial (STArrayP.poke rMode 99 regs))
  else pure unit

-- Frame stack helpers (ONLY regs + fStack, cached rFCap -> zero STArray.length calls!)

ensureFStack :: forall r. STArray r Int -> STArray r Int -> Int -> ST.ST r Unit
ensureFStack regs fStack need = do
  cap <- unsafePartial (STArrayP.peek rFCap regs)
  if cap < need then do
    let target = need + 128
    ST.while
      ( do
          c <- unsafePartial (STArrayP.peek rFCap regs)
          pure (c < target)
      )
      ( do
          c <- unsafePartial (STArrayP.peek rFCap regs)
          _ <- STArray.push 0 fStack
          void (unsafePartial (STArrayP.poke rFCap (c + 1) regs))
      )
  else pure unit

pushF :: forall r. STArray r Int -> STArray r Int -> Int -> ST.ST r Unit
pushF regs fStack v = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  ensureFStack regs fStack (t + 1)
  _ <- unsafePartial (STArrayP.poke t v fStack)
  void (unsafePartial (STArrayP.poke rFTop (t + 1) regs))

pushF2 :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
pushF2 regs fStack a tag = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  ensureFStack regs fStack (t + 2)
  _ <- unsafePartial (STArrayP.poke t a fStack)
  _ <- unsafePartial (STArrayP.poke (t + 1) tag fStack)
  void (unsafePartial (STArrayP.poke rFTop (t + 2) regs))

pushF3 :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
pushF3 regs fStack a b tag = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  ensureFStack regs fStack (t + 3)
  _ <- unsafePartial (STArrayP.poke t a fStack)
  _ <- unsafePartial (STArrayP.poke (t + 1) b fStack)
  _ <- unsafePartial (STArrayP.poke (t + 2) tag fStack)
  void (unsafePartial (STArrayP.poke rFTop (t + 3) regs))

pushF4 :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
pushF4 regs fStack a b c tag = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  ensureFStack regs fStack (t + 4)
  _ <- unsafePartial (STArrayP.poke t a fStack)
  _ <- unsafePartial (STArrayP.poke (t + 1) b fStack)
  _ <- unsafePartial (STArrayP.poke (t + 2) c fStack)
  _ <- unsafePartial (STArrayP.poke (t + 3) tag fStack)
  void (unsafePartial (STArrayP.poke rFTop (t + 4) regs))

pushF5 :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
pushF5 regs fStack a b c d tag = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  ensureFStack regs fStack (t + 5)
  _ <- unsafePartial (STArrayP.poke t a fStack)
  _ <- unsafePartial (STArrayP.poke (t + 1) b fStack)
  _ <- unsafePartial (STArrayP.poke (t + 2) c fStack)
  _ <- unsafePartial (STArrayP.poke (t + 3) d fStack)
  _ <- unsafePartial (STArrayP.poke (t + 4) tag fStack)
  void (unsafePartial (STArrayP.poke rFTop (t + 5) regs))

pushF6 :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
pushF6 regs fStack a b c d e tag = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  ensureFStack regs fStack (t + 6)
  _ <- unsafePartial (STArrayP.poke t a fStack)
  _ <- unsafePartial (STArrayP.poke (t + 1) b fStack)
  _ <- unsafePartial (STArrayP.poke (t + 2) c fStack)
  _ <- unsafePartial (STArrayP.poke (t + 3) d fStack)
  _ <- unsafePartial (STArrayP.poke (t + 4) e fStack)
  _ <- unsafePartial (STArrayP.poke (t + 5) tag fStack)
  void (unsafePartial (STArrayP.poke rFTop (t + 6) regs))

pushF7 :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
pushF7 regs fStack a b c d e f tag = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  ensureFStack regs fStack (t + 7)
  _ <- unsafePartial (STArrayP.poke t a fStack)
  _ <- unsafePartial (STArrayP.poke (t + 1) b fStack)
  _ <- unsafePartial (STArrayP.poke (t + 2) c fStack)
  _ <- unsafePartial (STArrayP.poke (t + 3) d fStack)
  _ <- unsafePartial (STArrayP.poke (t + 4) e fStack)
  _ <- unsafePartial (STArrayP.poke (t + 5) f fStack)
  _ <- unsafePartial (STArrayP.poke (t + 6) tag fStack)
  void (unsafePartial (STArrayP.poke rFTop (t + 7) regs))

pushF10 :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
pushF10 regs fStack a b c d e f g h i tag = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  ensureFStack regs fStack (t + 10)
  _ <- unsafePartial (STArrayP.poke t a fStack)
  _ <- unsafePartial (STArrayP.poke (t + 1) b fStack)
  _ <- unsafePartial (STArrayP.poke (t + 2) c fStack)
  _ <- unsafePartial (STArrayP.poke (t + 3) d fStack)
  _ <- unsafePartial (STArrayP.poke (t + 4) e fStack)
  _ <- unsafePartial (STArrayP.poke (t + 5) f fStack)
  _ <- unsafePartial (STArrayP.poke (t + 6) g fStack)
  _ <- unsafePartial (STArrayP.poke (t + 7) h fStack)
  _ <- unsafePartial (STArrayP.poke (t + 8) i fStack)
  _ <- unsafePartial (STArrayP.poke (t + 9) tag fStack)
  void (unsafePartial (STArrayP.poke rFTop (t + 10) regs))

popF :: forall r. STArray r Int -> STArray r Int -> ST.ST r Int
popF regs fStack = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  let t1 = t - 1
  _ <- unsafePartial (STArrayP.poke rFTop t1 regs)
  unsafePartial (STArrayP.peek t1 fStack)

peekFAt :: forall r. STArray r Int -> Int -> ST.ST r Int
peekFAt fStack idx = unsafePartial (STArrayP.peek idx fStack)

peekF :: forall r. STArray r Int -> STArray r Int -> Int -> ST.ST r Int
peekF regs fStack distFromTop = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  unsafePartial (STArrayP.peek (t - 1 - distFromTop) fStack)

setF :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
setF regs fStack distFromTop v = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  void (unsafePartial (STArrayP.poke (t - 1 - distFromTop) v fStack))

dropF :: forall r. STArray r Int -> Int -> ST.ST r Unit
dropF regs n = do
  t <- unsafePartial (STArrayP.peek rFTop regs)
  void (unsafePartial (STArrayP.poke rFTop (t - n) regs))

-- Arena node builders (ONLY regs + nodes!)

emitNode :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Int
emitNode regs nodes kind start end flags a b c d = do
  nid <- unsafePartial (STArrayP.peek rNodeCount regs)
  _ <- STArray.push kind nodes
  _ <- STArray.push start nodes
  _ <- STArray.push end nodes
  _ <- STArray.push flags nodes
  _ <- STArray.push a nodes
  _ <- STArray.push b nodes
  _ <- STArray.push c nodes
  _ <- STArray.push d nodes
  _ <- unsafePartial (STArrayP.poke rNodeCount (nid + 1) regs)
  pure nid

-- Scratch list & LIFO template helpers (ZERO ST.for closures, cached rScratchCap!)

beginList :: forall r. STArray r Int -> ST.ST r Int
beginList regs = unsafePartial (STArrayP.peek rScratchLen regs)

pushList :: forall r. STArray r Int -> STArray r Int -> Int -> ST.ST r Unit
pushList regs scratch nid = do
  top <- unsafePartial (STArrayP.peek rScratchLen regs)
  cap <- unsafePartial (STArrayP.peek rScratchCap regs)
  if top < cap then
    void (unsafePartial (STArrayP.poke top nid scratch))
  else do
    _ <- STArray.push nid scratch
    void (unsafePartial (STArrayP.poke rScratchCap (cap + 1) regs))
  void (unsafePartial (STArrayP.poke rScratchLen (top + 1) regs))

commitList :: forall r. STArray r Int -> STArray r Int -> STArray r Int -> Int -> ST.ST r Int
commitList regs children scratch base = do
  top <- unsafePartial (STArrayP.peek rScratchLen regs)
  let cnt = top - base
  start <- unsafePartial (STArrayP.peek rChildrenLen regs)
  if cnt == 0 then do
    _ <- unsafePartial (STArrayP.poke rAux 0 regs)
    pure start
  else do
    iRef <- STRef.new base
    ST.while
      ( do
          i <- STRef.read iRef
          pure (i < top)
      )
      ( do
          i <- STRef.read iRef
          v <- unsafePartial (STArrayP.peek i scratch)
          _ <- STArray.push v children
          void (STRef.write (i + 1) iRef)
      )
    _ <- unsafePartial (STArrayP.poke rChildrenLen (start + cnt) regs)
    _ <- unsafePartial (STArrayP.poke rScratchLen base regs)
    _ <- unsafePartial (STArrayP.poke rAux cnt regs)
    pure start

abortList :: forall r. STArray r Int -> Int -> ST.ST r Unit
abortList regs base = void (unsafePartial (STArrayP.poke rScratchLen base regs))

-- Commit interleaved `[q0, e0, q1, e1, ..., qm]` from `scratch[base..top)` into `children`:
-- Writes quasis `[q0..qm]` at `qStart` (length `qLen` stored in `rAux`),
-- followed immediately by expressions `[e0..e_{m-1}]` at `qStart + qLen` (length `qLen - 1`).
commitTpl :: forall r. STArray r Int -> STArray r Int -> STArray r Int -> Int -> ST.ST r Int
commitTpl regs children scratch base = do
  top <- unsafePartial (STArrayP.peek rScratchLen regs)
  let cnt = top - base
  let qLen = (cnt + 1) `zshr` 1
  start <- unsafePartial (STArrayP.peek rChildrenLen regs)
  -- Copy even slots (quasis)
  _ <- unsafePartial (STArrayP.poke rTmpIdx base regs)
  ST.while
    ( do
        i <- unsafePartial (STArrayP.peek rTmpIdx regs)
        pure (i < top)
    )
    ( do
        i <- unsafePartial (STArrayP.peek rTmpIdx regs)
        v <- unsafePartial (STArrayP.peek i scratch)
        _ <- STArray.push v children
        void (unsafePartial (STArrayP.poke rTmpIdx (i + 2) regs))
    )
  -- Copy odd slots (expressions)
  _ <- unsafePartial (STArrayP.poke rTmpIdx (base + 1) regs)
  ST.while
    ( do
        i <- unsafePartial (STArrayP.peek rTmpIdx regs)
        pure (i < top)
    )
    ( do
        i <- unsafePartial (STArrayP.peek rTmpIdx regs)
        v <- unsafePartial (STArrayP.peek i scratch)
        _ <- STArray.push v children
        void (unsafePartial (STArrayP.poke rTmpIdx (i + 2) regs))
    )
  _ <- unsafePartial (STArrayP.poke rChildrenLen (start + cnt) regs)
  _ <- unsafePartial (STArrayP.poke rScratchLen base regs)
  _ <- unsafePartial (STArrayP.poke rAux qLen regs)
  pure start

-- Lexer ST workers (ONLY cu, len, regs!)

nextTokenSpecial :: forall r. Array Int -> Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
nextTokenSpecial cu len regs p c tag =
  if tag == (-1) then do
    let res = scanNumber cu len p
    if res < 0 then setErr regs (-(res + 1)) eInvalidNum
    else do
      let endPos = res `zshr` 1
      _ <- unsafePartial (STArrayP.poke rTokKind tkNum regs)
      void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
  else if tag == (-2) then
    if p + 1 < len then
      let c1 = cuAt cu (p + 1)
      in if isIdentStart c1 then do
           let res = scanIdentRest cu len (p + 2) false
           if res < 0 then setErr regs (-(res + 1)) eInvalidUnicode
           else do
             let endPos = res `zshr` 1
             _ <- unsafePartial (STArrayP.poke rTokKind tkPrivateId regs)
             _ <- unsafePartial (STArrayP.poke rTokExtra (res .&. 1) regs)
             void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
         else if c1 == 92 then do
           let nxt = scanUnicodeEscape cu len (p + 1)
           if nxt < 0 then setErr regs (p + 1) eInvalidPrivEsc
           else do
             let res = scanIdentRest cu len nxt true
             if res < 0 then setErr regs (-(res + 1)) eInvalidUnicode
             else do
               let endPos = res `zshr` 1
               _ <- unsafePartial (STArrayP.poke rTokKind tkPrivateId regs)
               _ <- unsafePartial (STArrayP.poke rTokExtra 1 regs)
               void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
         else setErr regs p eUnexpectedHash
    else setErr regs p eUnexpectedHash
  else if tag == (-3) then do
    let nxt = scanUnicodeEscape cu len p
    if nxt < 0 then setErr regs p eInvalidUnicode
    else do
      let res = scanIdentRest cu len nxt true
      if res < 0 then setErr regs (-(res + 1)) eInvalidUnicode
      else do
        let endPos = res `zshr` 1
        _ <- unsafePartial (STArrayP.poke rTokKind tkIdent regs)
        _ <- unsafePartial (STArrayP.poke rTokExtra cwEsc regs)
        void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
  else if isIdentStart c then do
    let res = scanIdentRest cu len (p + 1) false
    if res < 0 then setErr regs (-(res + 1)) eInvalidUnicode
    else do
      let endPos = res `zshr` 1
      _ <- unsafePartial (STArrayP.poke rTokKind tkIdent regs)
      _ <- unsafePartial (STArrayP.poke rTokExtra (if (res .&. 1) /= 0 then cwEsc else cwNone) regs)
      void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
  else
    setErr regs p eUnexpectedChar

-- Pure 30-bit packed single-slice fast token scanner:
--   bits  0..6  (7 bits): tokKind (0..110)
--   bit   7     (1 bit):  hadNl (0..1)
--   bits  8..11 (4 bits): tokExtra (0..12)
--   bits 12..19 (8 bits): skipLen = tokStart - p0 (0..255)
--   bits 20..29 (10 bits): tokLen = tokEnd - tokStart (0..1023)
-- Returns -1 for EOF, comments, non-ASCII, escapes, errors, or long spans
-- (handled cleanly by nextTokenSlow).
packLex :: Int -> Int -> Int -> Int -> Int -> Int
packLex tk nl ex skipLen tokLen =
  tk .|. (nl `shl` 7) .|. (ex `shl` 8) .|. (skipLen `shl` 12) .|. (tokLen `shl` 20)

-- Self-recursive pure 30-bit packed single-slice fast token scanner:
-- Checks `c <= 32` in a single branch before whitespace tests (skipping 6 comparisons
-- on every non-whitespace char), handles A-Za-z identifiers with an inlined loop,
-- and hoists int32_array_slice_now() once across the entire token scan in purust.
lexFast :: Array Int -> Int -> Int -> Int -> Int -> Int
lexFast cu len p0 p nl
  | p >= len = -1
  | otherwise =
      let c = cuAt cu p
      in if c <= 32 then
           if c == 32 then
             lexFast cu len p0 (p + 1) nl
           else if c == 10 then
             lexFast cu len p0 (p + 1) 1
           else if c == 9 || c == 11 || c == 12 then
             lexFast cu len p0 (p + 1) nl
           else if c == 13 then
             lexFast cu len p0 (p + 1) 1
           else -1
         else
           let skipLen = p - p0
           in if skipLen >= 256 then -1
              else
                let lc = c .|. 32
                in if (lc >= 97 && lc <= 122) || c == 95 || c == 36 then
                     let
                       endAscii = scanIdentAscii cu len (p + 1)
                       needSlow =
                         if endAscii < len then
                           let ec = cuAt cu endAscii
                           in ec >= 92 && (ec == 92 || ec >= 0x80)
                         else false
                       tokLen = endAscii - p
                     in
                       if needSlow || tokLen >= 1024 then -1
                       else if tokLen < 2 || tokLen > 11 || c < 97 || c > 121 then
                         packLex tkIdent nl 0 skipLen tokLen
                       else
                         let kw = classifyIdentKnown cu p tokLen c
                         in packLex (kw `zshr` 4) nl (kw .&. 15) skipLen tokLen
                   else if c >= 48 && c <= 57 then
                     let res = scanNumber cu len p
                     in if res < 0 then -1
                        else
                          let
                            endPos = res `zshr` 1
                            tokLen = endPos - p
                          in if tokLen >= 1024 then -1
                             else packLex (if (res .&. 1) /= 0 then tkBigInt else tkNum) nl 0 skipLen tokLen
                   else if c == 34 || c == 39 then
                     let endPos = scanString cu len p c
                     in if endPos < 0 then -1
                        else
                          let tokLen = endPos - p
                          in if tokLen >= 1024 then -1
                             else packLex tkStr nl 0 skipLen tokLen
                   else if c == 47 || c >= 0x80 then -1
                   else case c of
                     40 -> packLex tkLParen nl 0 skipLen 1
                     41 -> packLex tkRParen nl 0 skipLen 1
                     44 -> packLex tkComma nl 0 skipLen 1
                     59 -> packLex tkSemi nl 0 skipLen 1
                     123 -> packLex tkLBrace nl 0 skipLen 1
                     125 -> packLex tkRBrace nl 0 skipLen 1
                     91 -> packLex tkLBracket nl 0 skipLen 1
                     93 -> packLex tkRBracket nl 0 skipLen 1
                     58 -> packLex tkColon nl 0 skipLen 1
                     126 -> packLex tkTilde nl 0 skipLen 1
                     96 -> packLex tkBackQuote nl 0 skipLen 1
                     _ ->
                       let pr = scanPunctPure cu len p c
                       in if pr >= 0 then packLex (pr `zshr` 3) nl 0 skipLen (pr .&. 7)
                          else -1

nextTokenSlow :: forall r. Array Int -> Int -> STArray r Int -> Int -> ST.ST r Unit
nextTokenSlow cu len regs p0 = do
  ep <- unsafePartial (STArrayP.peek rErrPos regs)
  if ep >= 0 then pure unit
  else do
    let spRes = skipSpace cu len p0 false
    if spRes < 0 then
      setErr regs (-(spRes + 1)) eUntermComment
    else do
      let p = spRes `zshr` 1
      let sawNl = spRes .&. 1
      _ <- unsafePartial (STArrayP.poke rHadNl sawNl regs)
      _ <- unsafePartial (STArrayP.poke rTokStart p regs)
      _ <- unsafePartial (STArrayP.poke rTokExtra 0 regs)
      if p >= len then do
        _ <- unsafePartial (STArrayP.poke rTokKind tkEof regs)
        void (unsafePartial (STArrayP.poke rTokEnd len regs))
      else do
        let c = cuAt cu p
        let lc = c .|. 32
        if (lc >= 97 && lc <= 122) || c == 95 || c == 36 then do
          let res = scanIdentRest cu len (p + 1) false
          if res < 0 then setErr regs (-(res + 1)) eInvalidUnicode
          else do
            let endPos = res `zshr` 1
            let hasEsc = (res .&. 1) /= 0
            let packed = if hasEsc then (tkIdent `shl` 4) .|. cwEsc else classifyIdent cu p endPos
            _ <- unsafePartial (STArrayP.poke rTokKind (packed `zshr` 4) regs)
            _ <- unsafePartial (STArrayP.poke rTokExtra (packed .&. 15) regs)
            void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
        else if c >= 48 && c <= 57 then do
          let res = scanNumber cu len p
          if res < 0 then setErr regs (-(res + 1)) eInvalidNum
          else do
            let endPos = res `zshr` 1
            let isBig = (res .&. 1) /= 0
            _ <- unsafePartial (STArrayP.poke rTokKind (if isBig then tkBigInt else tkNum) regs)
            void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
        else if c == 34 || c == 39 then do
          let endPos = scanString cu len p c
          if endPos < 0 then setErr regs (-(endPos + 1)) eUntermStr
          else do
            _ <- unsafePartial (STArrayP.poke rTokKind tkStr regs)
            void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
        else do
          let pr = scanPunctPure cu len p c
          if pr >= 0 then do
            let endPos = p + (pr .&. 7)
            _ <- unsafePartial (STArrayP.poke rTokKind (pr `zshr` 3) regs)
            void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
          else
            nextTokenSpecial cu len regs p c pr

nextToken :: forall r. Array Int -> Int -> STArray r Int -> ST.ST r Unit
nextToken cu len regs = do
  p0 <- unsafePartial (STArrayP.peek rTokEnd regs)
  if p0 < 0 then pure unit
  else do
    let packed = lexFast cu len p0 p0 0
    if packed >= 0 then do
      let start = p0 + ((packed `zshr` 12) .&. 255)
      let endPos = start + (packed `zshr` 20)
      let tk = packed .&. 127
      _ <- unsafePartial (STArrayP.poke rPrevEnd p0 regs)
      _ <- unsafePartial (STArrayP.poke rTokKind tk regs)
      _ <- unsafePartial (STArrayP.poke rHadNl ((packed `zshr` 7) .&. 1) regs)
      if tk == 1 then do
        _ <- unsafePartial (STArrayP.poke rTokExtra ((packed `zshr` 8) .&. 15) regs)
        _ <- unsafePartial (STArrayP.poke rTokStart start regs)
        void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
      else do
        _ <- unsafePartial (STArrayP.poke rTokStart start regs)
        void (unsafePartial (STArrayP.poke rTokEnd endPos regs))
    else do
      _ <- unsafePartial (STArrayP.poke rPrevEnd p0 regs)
      nextTokenSlow cu len regs p0

rescanRegexp :: forall r. Array Int -> Int -> STArray r Int -> ST.ST r Unit
rescanRegexp cu len regs = do
  start <- unsafePartial (STArrayP.peek rTokStart regs)
  let slashPos = scanRegexpBody cu len (start + 1) false
  if slashPos < 0 then
    setErr regs start eUntermRegex
  else do
    let flagEnd = scanRegexpFlags cu len (slashPos + 1) 0
    if flagEnd < 0 then
      setErr regs (slashPos + 1) eInvalidRegexFlag
    else do
      _ <- unsafePartial (STArrayP.poke rTokKind tkRegexp regs)
      _ <- unsafePartial (STArrayP.poke rTokExtra slashPos regs)
      void (unsafePartial (STArrayP.poke rTokEnd flagEnd regs))

-- Initialize flat register array (32 slots, zero STRef overhead!) and prime first token
initRegs :: forall r. Array Int -> Int -> Boolean -> STArray r Int -> ST.ST r Unit
initRegs cu len isModule regs = do
  let initPos = if len >= 2 && cuAt cu 0 == 35 && cuAt cu 1 == 33 then skipLine cu len 2 else 0
  let modInt = if isModule then 1 else 0
  _ <- STArray.push initPos regs -- 0: rPos
  _ <- STArray.push tkEof regs -- 1: rTokKind
  _ <- STArray.push 0 regs -- 2: rTokStart
  _ <- STArray.push initPos regs -- 3: rTokEnd
  _ <- STArray.push 0 regs -- 4: rTokExtra
  _ <- STArray.push 0 regs -- 5: rPrevEnd
  _ <- STArray.push 0 regs -- 6: rHadNl
  _ <- STArray.push (-1) regs -- 7: rErrPos
  _ <- STArray.push 0 regs -- 8: rMode
  _ <- STArray.push (-1) regs -- 9: rVal
  _ <- STArray.push 0 regs -- 10: rFTop
  _ <- STArray.push 0 regs -- 11: rNodeCount
  _ <- STArray.push 0 regs -- 12: rInFn
  _ <- STArray.push modInt regs -- 13: rInAsync
  _ <- STArray.push 0 regs -- 14: rInGen
  _ <- STArray.push modInt regs -- 15: rIsMod
  _ <- STArray.push 0 regs -- 16: rChildrenLen
  _ <- STArray.push 0 regs -- 17: rScratchLen
  _ <- STArray.push 0 regs -- 18: rAux
  _ <- STArray.push 0 regs -- 19: rArg0
  _ <- STArray.push 0 regs -- 20: rArg1
  _ <- STArray.push 0 regs -- 21: rArg2
  _ <- STArray.push 0 regs -- 22: rErrCode
  _ <- STArray.push 0 regs -- 23: rFCap
  _ <- STArray.push 0 regs -- 24: rScratchCap
  _ <- STArray.push 0 regs -- 25: rTmpIdx
  _ <- STArray.push 0 regs -- 26: rLoopCur
  _ <- STArray.push 0 regs -- 27: rLoopFlags
  _ <- STArray.push 0 regs -- 28: rLoopDone
  _ <- STArray.push 0 regs -- 29: rLoopTmp
  _ <- STArray.push 0 regs -- 30: spare
  _ <- STArray.push 0 regs -- 31: spare
  nextToken cu len regs

-- Iterative (100% non-recursive, zero heap alloc!) cover-grammar converter using LIFO `scratch`!
toAssignable :: forall r. STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> ST.ST r Unit
toAssignable regs nodes children scratch rootId = do
  if rootId < 0 then pure unit
  else do
    let roff = rootId `shl` 3
    rk <- getNode nodes roff
    if rk == nkIdentifier || rk == nkMemberExpression || rk == nkObjectPattern || rk == nkArrayPattern || rk == nkAssignmentPattern || rk == nkRestElement then
      pure unit
    else do
      base <- getReg regs rScratchLen
      pushList regs scratch rootId
      ST.while
        ( do
            t <- getReg regs rScratchLen
            pure (t > base)
        )
        ( do
            t <- getReg regs rScratchLen
            let t1 = t - 1
            setReg regs rScratchLen t1
            nid <- unsafePartial (STArrayP.peek t1 scratch)
            if nid >= 0 then do
              let off = nid `shl` 3
              k <- getNode nodes off
              if k == nkIdentifier || k == nkMemberExpression || k == nkObjectPattern || k == nkArrayPattern || k == nkAssignmentPattern || k == nkRestElement then
                pure unit
              else if k == nkAssignmentExpression then do
                op <- getNode nodes (off + 3)
                if op == tkEq then do
                  setNode nodes off nkAssignmentPattern
                  setNode nodes (off + 3) 0
                  lhs <- getNode nodes (off + 4)
                  pushList regs scratch lhs
                else do
                  p <- getNode nodes (off + 1)
                  setErr regs p eAssignRvalue
              else if k == nkObjectExpression then do
                setNode nodes off nkObjectPattern
                cStart <- getNode nodes (off + 4)
                cLen <- getNode nodes (off + 5)
                setReg regs rTmpIdx 0
                ST.while
                  ( do
                      i <- getReg regs rTmpIdx
                      pure (i < cLen)
                  )
                  ( do
                      i <- getReg regs rTmpIdx
                      setReg regs rTmpIdx (i + 1)
                      pid <- getChild children (cStart + i)
                      let poff = pid `shl` 3
                      pk <- getNode nodes poff
                      if pk == nkSpreadElement then do
                        setNode nodes poff nkRestElement
                        arg <- getNode nodes (poff + 4)
                        pushList regs scratch arg
                      else if pk == nkProperty then do
                        val <- getNode nodes (poff + 5)
                        pushList regs scratch val
                      else pure unit
                  )
              else if k == nkArrayExpression then do
                setNode nodes off nkArrayPattern
                cStart <- getNode nodes (off + 4)
                cLen <- getNode nodes (off + 5)
                setReg regs rTmpIdx 0
                ST.while
                  ( do
                      i <- getReg regs rTmpIdx
                      pure (i < cLen)
                  )
                  ( do
                      i <- getReg regs rTmpIdx
                      setReg regs rTmpIdx (i + 1)
                      eid <- getChild children (cStart + i)
                      if eid >= 0 then pushList regs scratch eid else pure unit
                  )
              else if k == nkSpreadElement then do
                setNode nodes off nkRestElement
                arg <- getNode nodes (off + 4)
                pushList regs scratch arg
              else do
                p <- getNode nodes (off + 1)
                setErr regs p eAssignRvalue
            else pure unit
        )

type RawToken =
  { kind :: Int
  , start :: Int
  , end :: Int
  }

tokenize :: String -> Either ParseError (Array RawToken)
tokenize src = ST.run do
  let cu = stringToCodeUnits src
  let len = Array.length cu
  regs <- STArray.new
  initRegs cu len true regs
  out <- STArray.new
  ST.while
    ( do
        tk <- unsafePartial (STArrayP.peek rTokKind regs)
        pure (tk /= tkEof)
    )
    ( do
        tk <- unsafePartial (STArrayP.peek rTokKind regs)
        s <- unsafePartial (STArrayP.peek rTokStart regs)
        e <- unsafePartial (STArrayP.peek rTokEnd regs)
        _ <- STArray.push { kind: tk, start: s, end: e } out
        nextToken cu len regs
    )
  ep <- unsafePartial (STArrayP.peek rErrPos regs)
  if ep >= 0 then do
    ec <- unsafePartial (STArrayP.peek rErrCode regs)
    pure (Left { pos: ep, message: errMsgOf ec })
  else do
    arr <- STArray.unsafeFreeze out
    pure (Right arr)
