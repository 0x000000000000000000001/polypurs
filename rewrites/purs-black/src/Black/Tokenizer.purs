module Black.Tokenizer
  ( Token(..)
  , tokKind
  , tokText
  , tokLine
  , tokCol
  , tokBlanks
  , tokenize
  , tkIdent
  , tkNumber
  , tkString
  , tkNewline
  , tkIndent
  , tkDedent
  , tkComment
  , tkInlineComment
  , tkEof
  , tkLParen
  , tkRParen
  , tkLBracket
  , tkRBracket
  , tkLBrace
  , tkRBrace
  , tkComma
  , tkColon
  , tkDot
  , tkSemi
  , tkAt
  , tkAssign
  , tkArrow
  , tkEllipsis
  , tkWalrus
  , tkPlus
  , tkMinus
  , tkStar
  , tkDoubleStar
  , tkSlash
  , tkDoubleSlash
  , tkPercent
  , tkAmp
  , tkPipe
  , tkCaret
  , tkTilde
  , tkLShift
  , tkRShift
  , tkEq
  , tkNeq
  , tkLt
  , tkLe
  , tkGt
  , tkGe
  , tkAugAssign
  , tkKwFalse
  , tkKwNone
  , tkKwTrue
  , tkKwAnd
  , tkKwAs
  , tkKwAssert
  , tkKwAsync
  , tkKwAwait
  , tkKwBreak
  , tkKwClass
  , tkKwContinue
  , tkKwDef
  , tkKwDel
  , tkKwElif
  , tkKwElse
  , tkKwExcept
  , tkKwFinally
  , tkKwFor
  , tkKwFrom
  , tkKwGlobal
  , tkKwIf
  , tkKwImport
  , tkKwIn
  , tkKwIs
  , tkKwLambda
  , tkKwNonlocal
  , tkKwNot
  , tkKwOr
  , tkKwPass
  , tkKwRaise
  , tkKwReturn
  , tkKwTry
  , tkKwWhile
  , tkKwWith
  , tkKwYield
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as CU
import Partial.Unsafe (unsafePartial)

-- | Compact 5-field ADT Token (zero dynamic record-field overhead on Go/Rust/JS):
-- | Token kind text line col blanks
data Token = Token Int String Int Int Int

tokKind :: Token -> Int
tokKind (Token k _ _ _ _) = k

tokText :: Token -> String
tokText (Token _ t _ _ _) = t

tokLine :: Token -> Int
tokLine (Token _ _ l _ _) = l

tokCol :: Token -> Int
tokCol (Token _ _ _ c _) = c

tokBlanks :: Token -> Int
tokBlanks (Token _ _ _ _ b) = b

tkIdent :: Int
tkIdent = 1

tkNumber :: Int
tkNumber = 2

tkString :: Int
tkString = 3

tkNewline :: Int
tkNewline = 4

tkIndent :: Int
tkIndent = 5

tkDedent :: Int
tkDedent = 6

tkComment :: Int
tkComment = 7

tkInlineComment :: Int
tkInlineComment = 8

tkEof :: Int
tkEof = 9

tkLParen :: Int
tkLParen = 10

tkRParen :: Int
tkRParen = 11

tkLBracket :: Int
tkLBracket = 12

tkRBracket :: Int
tkRBracket = 13

tkLBrace :: Int
tkLBrace = 14

tkRBrace :: Int
tkRBrace = 15

tkComma :: Int
tkComma = 16

tkColon :: Int
tkColon = 17

tkDot :: Int
tkDot = 18

tkSemi :: Int
tkSemi = 19

tkAt :: Int
tkAt = 20

tkAssign :: Int
tkAssign = 21

tkArrow :: Int
tkArrow = 22

tkEllipsis :: Int
tkEllipsis = 23

tkWalrus :: Int
tkWalrus = 24

tkPlus :: Int
tkPlus = 25

tkMinus :: Int
tkMinus = 26

tkStar :: Int
tkStar = 27

tkDoubleStar :: Int
tkDoubleStar = 28

tkSlash :: Int
tkSlash = 29

tkDoubleSlash :: Int
tkDoubleSlash = 30

tkPercent :: Int
tkPercent = 31

tkAmp :: Int
tkAmp = 32

tkPipe :: Int
tkPipe = 33

tkCaret :: Int
tkCaret = 34

tkTilde :: Int
tkTilde = 35

tkLShift :: Int
tkLShift = 36

tkRShift :: Int
tkRShift = 37

tkEq :: Int
tkEq = 38

tkNeq :: Int
tkNeq = 39

tkLt :: Int
tkLt = 40

tkLe :: Int
tkLe = 41

tkGt :: Int
tkGt = 42

tkGe :: Int
tkGe = 43

tkAugAssign :: Int
tkAugAssign = 44

tkKwFalse :: Int
tkKwFalse = 60

tkKwNone :: Int
tkKwNone = 61

tkKwTrue :: Int
tkKwTrue = 62

tkKwAnd :: Int
tkKwAnd = 63

tkKwAs :: Int
tkKwAs = 64

tkKwAssert :: Int
tkKwAssert = 65

tkKwAsync :: Int
tkKwAsync = 66

tkKwAwait :: Int
tkKwAwait = 67

tkKwBreak :: Int
tkKwBreak = 68

tkKwClass :: Int
tkKwClass = 69

tkKwContinue :: Int
tkKwContinue = 70

tkKwDef :: Int
tkKwDef = 71

tkKwDel :: Int
tkKwDel = 72

tkKwElif :: Int
tkKwElif = 73

tkKwElse :: Int
tkKwElse = 74

tkKwExcept :: Int
tkKwExcept = 75

tkKwFinally :: Int
tkKwFinally = 76

tkKwFor :: Int
tkKwFor = 77

tkKwFrom :: Int
tkKwFrom = 78

tkKwGlobal :: Int
tkKwGlobal = 79

tkKwIf :: Int
tkKwIf = 80

tkKwImport :: Int
tkKwImport = 81

tkKwIn :: Int
tkKwIn = 82

tkKwIs :: Int
tkKwIs = 83

tkKwLambda :: Int
tkKwLambda = 84

tkKwNonlocal :: Int
tkKwNonlocal = 85

tkKwNot :: Int
tkKwNot = 86

tkKwOr :: Int
tkKwOr = 87

tkKwPass :: Int
tkKwPass = 88

tkKwRaise :: Int
tkKwRaise = 89

tkKwReturn :: Int
tkKwReturn = 90

tkKwTry :: Int
tkKwTry = 91

tkKwWhile :: Int
tkKwWhile = 92

tkKwWith :: Int
tkKwWith = 93

tkKwYield :: Int
tkKwYield = 94

-- | Fast indentation-sensitive Python 3 tokenizer with zero-allocation unboxed-Int TCO scanners.
tokenize :: String -> Either String (Array Token)
tokenize src =
  let
    cs = CU.toCharArray src
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      indentStack <- STArray.new
      _ <- STArray.push 0 indentStack
      posRef <- STRef.new 0
      lineRef <- STRef.new 1
      lineStartRef <- STRef.new 0
      atLineStartRef <- STRef.new true
      bracketDepthRef <- STRef.new 0
      pendingBlanksRef <- STRef.new 0
      hadTokenOnLineRef <- STRef.new false
      firstOnLogicalLineRef <- STRef.new true
      errRef <- STRef.new (Nothing :: Maybe String)

      let
        charAt idx =
          if idx < len then toCharCode (unsafePartial (Array.unsafeIndex cs idx))
          else -1

        emitDedentWithLift nextTop lineNum = do
          nOut <- STArray.length out
          lifted <- STArray.new
          kRef <- STRef.new (nOut - 1)
          keepScanning <- STRef.new true
          ST.while (STRef.read keepScanning) do
            k <- STRef.read kRef
            if k < 0 then do
              _ <- STRef.write false keepScanning
              pure unit
            else do
              mTok <- STArray.peek k out
              case mTok of
                Just t@(Token tk _ _ tcol _) | tk == tkComment && tcol <= nextTop -> do
                  _ <- STArray.push t lifted
                  _ <- STArray.pop out
                  _ <- STRef.write (k - 1) kRef
                  pure unit
                _ -> do
                  _ <- STRef.write false keepScanning
                  pure unit
          _ <- STArray.push (Token tkDedent "" lineNum nextTop 0) out
          nLift <- STArray.length lifted
          ST.for 0 nLift \j -> do
            let idx = nLift - 1 - j
            mT <- STArray.peek idx lifted
            case mT of
              Just t -> void (STArray.push t out)
              Nothing -> pure unit

        emitDedentsTo targetCol lineNum = do
          doneRef <- STRef.new false
          ST.while (map not (STRef.read doneRef)) do
            sLen <- STArray.length indentStack
            top <- map (fromMaybe 0) (STArray.peek (sLen - 1) indentStack)
            if targetCol < top && sLen > 1 then do
              _ <- STArray.pop indentStack
              nextTop <- map (fromMaybe 0) (STArray.peek (sLen - 2) indentStack)
              emitDedentWithLift nextTop lineNum
            else do
              _ <- STRef.write true doneRef
              pure unit

      ST.while
        ( do
            p <- STRef.read posRef
            e <- STRef.read errRef
            pure (p < len && e == Nothing)
        )
        do
          atStart <- STRef.read atLineStartRef
          bDepth <- STRef.read bracketDepthRef
          if atStart && bDepth == 0 then do
            p0 <- STRef.read posRef
            let p = scanIndentEnd cs len p0
            let col = if p == p0 then 0 else computeIndentCol cs p0 p 0
            _ <- STRef.write p posRef
            let c = charAt p
            if p >= len then
              pure unit
            else if c == 0x0A || c == 0x0D then do
              let nextP = if c == 0x0D && charAt (p + 1) == 0x0A then p + 2 else p + 1
              _ <- STRef.write nextP posRef
              _ <- STRef.modify (_ + 1) lineRef
              _ <- STRef.write nextP lineStartRef
              _ <- STRef.modify (_ + 1) pendingBlanksRef
              pure unit
            else if c == 0x23 then do
              let cEnd = scanCommentEnd cs len p
              lineNum <- STRef.read lineRef
              blanks <- STRef.read pendingBlanksRef
              _ <- STRef.write 0 pendingBlanksRef
              _ <- STArray.push (Token tkComment (CU.slice p cEnd src) lineNum col blanks) out
              let ec = charAt cEnd
              let
                nextP =
                  if ec == 0x0D && charAt (cEnd + 1) == 0x0A then cEnd + 2
                  else if ec == 0x0A || ec == 0x0D then cEnd + 1
                  else cEnd
              _ <- STRef.write nextP posRef
              when (nextP > cEnd) do
                _ <- STRef.modify (_ + 1) lineRef
                _ <- STRef.write nextP lineStartRef
                pure unit
            else do
              lineNum <- STRef.read lineRef
              sLen <- STArray.length indentStack
              top <- map (fromMaybe 0) (STArray.peek (sLen - 1) indentStack)
              if col > top then do
                _ <- STArray.push col indentStack
                _ <- STArray.push (Token tkIndent "" lineNum col 0) out
                pure unit
              else if col < top then
                emitDedentsTo col lineNum
              else
                pure unit
              _ <- STRef.write false atLineStartRef
              _ <- STRef.write false hadTokenOnLineRef
              _ <- STRef.write true firstOnLogicalLineRef
              pure unit
          else do
            p0 <- STRef.read posRef
            let p = skipInlineSpaces cs len p0
            if p >= len then do
              _ <- STRef.write p posRef
              pure unit
            else do
              let c = charAt p
              if c == 0x5C && (charAt (p + 1) == 0x0A || (charAt (p + 1) == 0x0D && charAt (p + 2) == 0x0A)) then do
                let nextP = if charAt (p + 1) == 0x0D then p + 3 else p + 2
                _ <- STRef.write nextP posRef
                _ <- STRef.modify (_ + 1) lineRef
                _ <- STRef.write nextP lineStartRef
                pure unit
              else if c == 0x0A || c == 0x0D then do
                let nextP = if c == 0x0D && charAt (p + 1) == 0x0A then p + 2 else p + 1
                lineNum <- STRef.read lineRef
                hadTok <- STRef.read hadTokenOnLineRef
                if bDepth == 0 then do
                  when hadTok do
                    _ <- STArray.push (Token tkNewline "\n" lineNum 0 0) out
                    pure unit
                  _ <- STRef.write true atLineStartRef
                  pure unit
                else do
                  when (not hadTok) do
                    _ <- STRef.modify (_ + 1) pendingBlanksRef
                    pure unit
                _ <- STRef.write false hadTokenOnLineRef
                _ <- STRef.write nextP posRef
                _ <- STRef.modify (_ + 1) lineRef
                _ <- STRef.write nextP lineStartRef
                pure unit
              else if c == 0x23 then do
                let cEnd = scanCommentEnd cs len p
                lineNum <- STRef.read lineRef
                lStart <- STRef.read lineStartRef
                hadTok <- STRef.read hadTokenOnLineRef
                blanks <- if hadTok then pure 0 else do
                  b <- STRef.read pendingBlanksRef
                  _ <- STRef.write 0 pendingBlanksRef
                  pure b
                _ <- STArray.push
                  (Token (if hadTok then tkInlineComment else tkComment) (CU.slice p cEnd src) lineNum (p - lStart) blanks)
                  out
                _ <- STRef.write cEnd posRef
                pure unit
              else do
                lineNum <- STRef.read lineRef
                lStart <- STRef.read lineStartRef
                let col = p - lStart
                isFirst <- STRef.read firstOnLogicalLineRef
                blanks <-
                  if isFirst && bDepth == 0 then do
                    b <- STRef.read pendingBlanksRef
                    _ <- STRef.write 0 pendingBlanksRef
                    _ <- STRef.write false firstOnLogicalLineRef
                    pure b
                  else do
                    when (bDepth > 0) do
                      _ <- STRef.write 0 pendingBlanksRef
                      pure unit
                    pure 0
                _ <- STRef.write true hadTokenOnLineRef

                let strPrefixLen = detectStringPrefix cs len p
                if strPrefixLen >= 0 then do
                  let qPos = p + strPrefixLen
                  let qChar = charAt qPos
                  let isF = prefixHasF cs p qPos
                  let isTriple = qPos + 2 < len && charAt (qPos + 1) == qChar && charAt (qPos + 2) == qChar
                  let initPos = if isTriple then qPos + 3 else qPos + 1
                  let endPos =
                        if not isTriple then scanSimpleStringEnd cs len initPos qChar isF 0
                        else scanTripleStringEnd cs len initPos qChar isF 0
                  if endPos < 0 then do
                    _ <- STRef.write (Just ("Unterminated string literal at line " <> show lineNum)) errRef
                    pure unit
                  else do
                    _ <- STArray.push (Token tkString (CU.slice p endPos src) lineNum col blanks) out
                    _ <- STRef.write endPos posRef
                    -- Update lineNum/lineStart only if the string actually contained newlines (rare!)
                    let nlCount = countNewlines cs initPos endPos 0
                    when (nlCount > 0) do
                      _ <- STRef.write (lineNum + nlCount) lineRef
                      _ <- STRef.write (lastNewlineAfter cs initPos endPos 0) lineStartRef
                      pure unit
                else if isIdentStart c then do
                  let endPos = scanIdentEnd cs len (p + 1)
                  let word = CU.slice p endPos src
                  let kw = classifyKeyword word
                  _ <- STArray.push (Token kw word lineNum col blanks) out
                  _ <- STRef.write endPos posRef
                  pure unit
                else if isDigit c || (c == 0x2E && isDigit (charAt (p + 1))) then do
                  let endPos = scanNumberFast cs len p
                  _ <- STArray.push (Token tkNumber (CU.slice p endPos src) lineNum col blanks) out
                  _ <- STRef.write endPos posRef
                  pure unit
                else do
                  let c1 = charAt (p + 1)
                  let c2 = charAt (p + 2)
                  case c of
                    0x28 -> do
                      _ <- STRef.modify (_ + 1) bracketDepthRef
                      _ <- STArray.push (Token tkLParen "(" lineNum col blanks) out
                      _ <- STRef.write (p + 1) posRef
                      pure unit
                    0x29 -> do
                      _ <- STRef.modify (\d -> if d > 0 then d - 1 else 0) bracketDepthRef
                      _ <- STArray.push (Token tkRParen ")" lineNum col blanks) out
                      _ <- STRef.write (p + 1) posRef
                      pure unit
                    0x5B -> do
                      _ <- STRef.modify (_ + 1) bracketDepthRef
                      _ <- STArray.push (Token tkLBracket "[" lineNum col blanks) out
                      _ <- STRef.write (p + 1) posRef
                      pure unit
                    0x5D -> do
                      _ <- STRef.modify (\d -> if d > 0 then d - 1 else 0) bracketDepthRef
                      _ <- STArray.push (Token tkRBracket "]" lineNum col blanks) out
                      _ <- STRef.write (p + 1) posRef
                      pure unit
                    0x7B -> do
                      _ <- STRef.modify (_ + 1) bracketDepthRef
                      _ <- STArray.push (Token tkLBrace "{" lineNum col blanks) out
                      _ <- STRef.write (p + 1) posRef
                      pure unit
                    0x7D -> do
                      _ <- STRef.modify (\d -> if d > 0 then d - 1 else 0) bracketDepthRef
                      _ <- STArray.push (Token tkRBrace "}" lineNum col blanks) out
                      _ <- STRef.write (p + 1) posRef
                      pure unit
                    0x2C -> do
                      _ <- STArray.push (Token tkComma "," lineNum col blanks) out
                      _ <- STRef.write (p + 1) posRef
                      pure unit
                    0x3B -> do
                      _ <- STArray.push (Token tkSemi ";" lineNum col blanks) out
                      _ <- STRef.write (p + 1) posRef
                      pure unit
                    0x7E -> do
                      _ <- STArray.push (Token tkTilde "~" lineNum col blanks) out
                      _ <- STRef.write (p + 1) posRef
                      pure unit
                    0x3A ->
                      if c1 == 0x3D then do
                        _ <- STArray.push (Token tkWalrus ":=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkColon ":" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x2E ->
                      if c1 == 0x2E && c2 == 0x2E then do
                        _ <- STArray.push (Token tkEllipsis "..." lineNum col blanks) out
                        _ <- STRef.write (p + 3) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkDot "." lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x3D ->
                      if c1 == 0x3D then do
                        _ <- STArray.push (Token tkEq "==" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkAssign "=" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x21 ->
                      if c1 == 0x3D then do
                        _ <- STArray.push (Token tkNeq "!=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STRef.write (Just ("Unexpected '!' at line " <> show lineNum)) errRef
                        pure unit
                    0x2B ->
                      if c1 == 0x3D then do
                        _ <- STArray.push (Token tkAugAssign "+=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkPlus "+" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x2D ->
                      if c1 == 0x3E then do
                        _ <- STArray.push (Token tkArrow "->" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else if c1 == 0x3D then do
                        _ <- STArray.push (Token tkAugAssign "-=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkMinus "-" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x2A ->
                      if c1 == 0x2A then
                        if c2 == 0x3D then do
                          _ <- STArray.push (Token tkAugAssign "**=" lineNum col blanks) out
                          _ <- STRef.write (p + 3) posRef
                          pure unit
                        else do
                          _ <- STArray.push (Token tkDoubleStar "**" lineNum col blanks) out
                          _ <- STRef.write (p + 2) posRef
                          pure unit
                      else if c1 == 0x3D then do
                        _ <- STArray.push (Token tkAugAssign "*=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkStar "*" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x2F ->
                      if c1 == 0x2F then
                        if c2 == 0x3D then do
                          _ <- STArray.push (Token tkAugAssign "//=" lineNum col blanks) out
                          _ <- STRef.write (p + 3) posRef
                          pure unit
                        else do
                          _ <- STArray.push (Token tkDoubleSlash "//" lineNum col blanks) out
                          _ <- STRef.write (p + 2) posRef
                          pure unit
                      else if c1 == 0x3D then do
                        _ <- STArray.push (Token tkAugAssign "/=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkSlash "/" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x25 ->
                      if c1 == 0x3D then do
                        _ <- STArray.push (Token tkAugAssign "%=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkPercent "%" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x40 ->
                      if c1 == 0x3D then do
                        _ <- STArray.push (Token tkAugAssign "@=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkAt "@" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x26 ->
                      if c1 == 0x3D then do
                        _ <- STArray.push (Token tkAugAssign "&=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkAmp "&" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x7C ->
                      if c1 == 0x3D then do
                        _ <- STArray.push (Token tkAugAssign "|=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkPipe "|" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x5E ->
                      if c1 == 0x3D then do
                        _ <- STArray.push (Token tkAugAssign "^=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkCaret "^" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x3C ->
                      if c1 == 0x3C then
                        if c2 == 0x3D then do
                          _ <- STArray.push (Token tkAugAssign "<<=" lineNum col blanks) out
                          _ <- STRef.write (p + 3) posRef
                          pure unit
                        else do
                          _ <- STArray.push (Token tkLShift "<<" lineNum col blanks) out
                          _ <- STRef.write (p + 2) posRef
                          pure unit
                      else if c1 == 0x3D then do
                        _ <- STArray.push (Token tkLe "<=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkLt "<" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    0x3E ->
                      if c1 == 0x3E then
                        if c2 == 0x3D then do
                          _ <- STArray.push (Token tkAugAssign ">>=" lineNum col blanks) out
                          _ <- STRef.write (p + 3) posRef
                          pure unit
                        else do
                          _ <- STArray.push (Token tkRShift ">>" lineNum col blanks) out
                          _ <- STRef.write (p + 2) posRef
                          pure unit
                      else if c1 == 0x3D then do
                        _ <- STArray.push (Token tkGe ">=" lineNum col blanks) out
                        _ <- STRef.write (p + 2) posRef
                        pure unit
                      else do
                        _ <- STArray.push (Token tkGt ">" lineNum col blanks) out
                        _ <- STRef.write (p + 1) posRef
                        pure unit
                    _ -> do
                      _ <- STRef.write (Just ("Unexpected character code " <> show c <> " at line " <> show lineNum)) errRef
                      pure unit

      mErr <- STRef.read errRef
      case mErr of
        Just err -> pure (Left err)
        Nothing -> do
          lineNum <- STRef.read lineRef
          hadTok <- STRef.read hadTokenOnLineRef
          bDepth <- STRef.read bracketDepthRef
          when (hadTok && bDepth == 0) do
            _ <- STArray.push (Token tkNewline "\n" lineNum 0 0) out
            pure unit
          emitDedentsTo 0 lineNum
          _ <- STArray.push (Token tkEof "" lineNum 0 0) out
          toks <- STArray.unsafeFreeze out
          pure (Right toks)

-- Zero-allocation unboxed-Int TCO inner scanners
scanIndentEnd :: Array Char -> Int -> Int -> Int
scanIndentEnd cs len p
  | p >= len = p
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs p))
      in if c == 0x20 || c == 0x09 || c == 0x0C then scanIndentEnd cs len (p + 1) else p

computeIndentCol :: Array Char -> Int -> Int -> Int -> Int
computeIndentCol cs p end col
  | p >= end = col
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs p))
      in
        if c == 0x20 then computeIndentCol cs (p + 1) end (col + 1)
        else if c == 0x09 then computeIndentCol cs (p + 1) end ((col / 8 + 1) * 8)
        else computeIndentCol cs (p + 1) end col

skipInlineSpaces :: Array Char -> Int -> Int -> Int
skipInlineSpaces cs len p
  | p >= len = p
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs p))
      in if c == 0x20 || c == 0x09 || c == 0x0C then skipInlineSpaces cs len (p + 1) else p

scanCommentEnd :: Array Char -> Int -> Int -> Int
scanCommentEnd cs len p
  | p >= len = p
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs p))
      in if c == 0x0A || c == 0x0D then p else scanCommentEnd cs len (p + 1)

scanIdentEnd :: Array Char -> Int -> Int -> Int
scanIdentEnd cs len p
  | p >= len = p
  | otherwise =
      if isIdentCont (toCharCode (unsafePartial (Array.unsafeIndex cs p))) then scanIdentEnd cs len (p + 1)
      else p

isDigit :: Int -> Boolean
isDigit c = c >= 0x30 && c <= 0x39

isHexDigit :: Int -> Boolean
isHexDigit c =
  (c >= 0x30 && c <= 0x39)
    || (c >= 0x41 && c <= 0x46)
    || (c >= 0x61 && c <= 0x66)

isIdentStart :: Int -> Boolean
isIdentStart c =
  (c >= 0x41 && c <= 0x5A)
    || (c >= 0x61 && c <= 0x7A)
    || c == 0x5F
    || c >= 0x80

isIdentCont :: Int -> Boolean
isIdentCont c = isIdentStart c || isDigit c

isPrefixChar :: Int -> Boolean
isPrefixChar c =
  c == 0x72 || c == 0x52
    || c == 0x62 || c == 0x42
    || c == 0x66 || c == 0x46
    || c == 0x75 || c == 0x55

detectStringPrefix :: Array Char -> Int -> Int -> Int
detectStringPrefix cs len p =
  let
    c0 = toCharCode (unsafePartial (Array.unsafeIndex cs p))
  in
    if c0 == 0x22 || c0 == 0x27 then 0
    else if isPrefixChar c0 && p + 1 < len then
      let c1 = toCharCode (unsafePartial (Array.unsafeIndex cs (p + 1)))
      in
        if c1 == 0x22 || c1 == 0x27 then 1
        else if isPrefixChar c1 && p + 2 < len then
          let c2 = toCharCode (unsafePartial (Array.unsafeIndex cs (p + 2)))
          in if c2 == 0x22 || c2 == 0x27 then 2 else -1
        else -1
    else -1

prefixHasF :: Array Char -> Int -> Int -> Boolean
prefixHasF cs start end =
  if start >= end then false
  else
    let c0 = toCharCode (unsafePartial (Array.unsafeIndex cs start))
    in
      if c0 == 0x66 || c0 == 0x46 then true
      else if start + 1 < end then
        let c1 = toCharCode (unsafePartial (Array.unsafeIndex cs (start + 1)))
        in c1 == 0x66 || c1 == 0x46
      else false

-- | Zero-allocation single-line string scanner returning endPos (or -1 on error).
scanSimpleStringEnd :: Array Char -> Int -> Int -> Int -> Boolean -> Int -> Int
scanSimpleStringEnd cs len p qChar isF bd
  | p >= len = -1
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs p))
      in
        if isF && bd > 0 then
          if c == 0x7B then scanSimpleStringEnd cs len (p + 1) qChar isF (bd + 1)
          else if c == 0x7D then scanSimpleStringEnd cs len (p + 1) qChar isF (bd - 1)
          else if c == 0x22 || c == 0x27 then
            let
              nTriple =
                p + 2 < len
                  && toCharCode (unsafePartial (Array.unsafeIndex cs (p + 1))) == c
                  && toCharCode (unsafePartial (Array.unsafeIndex cs (p + 2))) == c
              nextP =
                if nTriple then scanTripleStringEnd cs len (p + 3) c false 0
                else scanSimpleStringEnd cs len (p + 1) c false 0
            in if nextP < 0 then -1 else scanSimpleStringEnd cs len nextP qChar isF bd
          else scanSimpleStringEnd cs len (p + 1) qChar isF bd
        else if c == 0x5C then
          if p + 1 >= len then -1
          else if toCharCode (unsafePartial (Array.unsafeIndex cs (p + 1))) == 0x0D
            && p + 2 < len
            && toCharCode (unsafePartial (Array.unsafeIndex cs (p + 2))) == 0x0A
          then scanSimpleStringEnd cs len (p + 3) qChar isF bd
          else scanSimpleStringEnd cs len (p + 2) qChar isF bd
        else if isF && c == 0x7B then
          if p + 1 < len && toCharCode (unsafePartial (Array.unsafeIndex cs (p + 1))) == 0x7B then
            scanSimpleStringEnd cs len (p + 2) qChar isF bd
          else
            scanSimpleStringEnd cs len (p + 1) qChar isF (bd + 1)
        else if c == qChar then p + 1
        else if c == 0x0A || c == 0x0D then -1
        else scanSimpleStringEnd cs len (p + 1) qChar isF bd

-- | Zero-allocation triple-quoted string scanner returning endPos (or -1 on error).
scanTripleStringEnd :: Array Char -> Int -> Int -> Int -> Boolean -> Int -> Int
scanTripleStringEnd cs len p qChar isF bd
  | p >= len = -1
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs p))
      in
        if isF && bd > 0 then
          if c == 0x7B then scanTripleStringEnd cs len (p + 1) qChar isF (bd + 1)
          else if c == 0x7D then scanTripleStringEnd cs len (p + 1) qChar isF (bd - 1)
          else if c == 0x22 || c == 0x27 then
            let
              nTriple =
                p + 2 < len
                  && toCharCode (unsafePartial (Array.unsafeIndex cs (p + 1))) == c
                  && toCharCode (unsafePartial (Array.unsafeIndex cs (p + 2))) == c
              nextP =
                if nTriple then scanTripleStringEnd cs len (p + 3) c false 0
                else scanSimpleStringEnd cs len (p + 1) c false 0
            in if nextP < 0 then -1 else scanTripleStringEnd cs len nextP qChar isF bd
          else scanTripleStringEnd cs len (p + 1) qChar isF bd
        else if c == 0x5C then
          if p + 1 >= len then -1
          else scanTripleStringEnd cs len (p + 2) qChar isF bd
        else if isF && c == 0x7B then
          if p + 1 < len && toCharCode (unsafePartial (Array.unsafeIndex cs (p + 1))) == 0x7B then
            scanTripleStringEnd cs len (p + 2) qChar isF bd
          else
            scanTripleStringEnd cs len (p + 1) qChar isF (bd + 1)
        else if c == qChar
          && p + 2 < len
          && toCharCode (unsafePartial (Array.unsafeIndex cs (p + 1))) == qChar
          && toCharCode (unsafePartial (Array.unsafeIndex cs (p + 2))) == qChar
        then p + 3
        else scanTripleStringEnd cs len (p + 1) qChar isF bd

countNewlines :: Array Char -> Int -> Int -> Int -> Int
countNewlines cs i end acc
  | i >= end = acc
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
      in
        if c == 0x0A then countNewlines cs (i + 1) end (acc + 1)
        else if c == 0x0D then
          if i + 1 < end && toCharCode (unsafePartial (Array.unsafeIndex cs (i + 1))) == 0x0A then
            countNewlines cs (i + 2) end (acc + 1)
          else
            countNewlines cs (i + 1) end (acc + 1)
        else countNewlines cs (i + 1) end acc

lastNewlineAfter :: Array Char -> Int -> Int -> Int -> Int
lastNewlineAfter cs i end best
  | i >= end = best
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
      in
        if c == 0x0A then lastNewlineAfter cs (i + 1) end (i + 1)
        else if c == 0x0D then
          if i + 1 < end && toCharCode (unsafePartial (Array.unsafeIndex cs (i + 1))) == 0x0A then
            lastNewlineAfter cs (i + 2) end (i + 2)
          else
            lastNewlineAfter cs (i + 1) end (i + 1)
        else lastNewlineAfter cs (i + 1) end best

scanNumberFast :: Array Char -> Int -> Int -> Int
scanNumberFast cs len start =
  let
    at idx = if idx < len then toCharCode (unsafePartial (Array.unsafeIndex cs idx)) else -1
    c0 = at start
    c1 = at (start + 1)
  in
    if c0 == 0x30 && (c1 == 0x78 || c1 == 0x58) then
      scanHexDigits cs len (start + 2)
    else if c0 == 0x30 && (c1 == 0x62 || c1 == 0x42 || c1 == 0x6F || c1 == 0x4F) then
      scanDecDigits cs len (start + 2)
    else
      let
        p1 = scanDecDigits cs len start
        p2 = if at p1 == 0x2E then scanDecDigits cs len (p1 + 1) else p1
        ce = at p2
        p3 =
          if ce == 0x65 || ce == 0x45 then
            let
              csign = at (p2 + 1)
              afterSign = if csign == 0x2B || csign == 0x2D then p2 + 2 else p2 + 1
            in if isDigit (at afterSign) then scanDecDigits cs len afterSign else p2
          else p2
        cj = at p3
      in
        if cj == 0x6A || cj == 0x4A then p3 + 1 else p3

scanHexDigits :: Array Char -> Int -> Int -> Int
scanHexDigits cs len p
  | p >= len = p
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs p))
      in if isHexDigit c || c == 0x5F then scanHexDigits cs len (p + 1) else p

scanDecDigits :: Array Char -> Int -> Int -> Int
scanDecDigits cs len p
  | p >= len = p
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs p))
      in if isDigit c || c == 0x5F then scanDecDigits cs len (p + 1) else p

classifyKeyword :: String -> Int
classifyKeyword w = case w of
  "False" -> tkKwFalse
  "None" -> tkKwNone
  "True" -> tkKwTrue
  "and" -> tkKwAnd
  "as" -> tkKwAs
  "assert" -> tkKwAssert
  "async" -> tkKwAsync
  "await" -> tkKwAwait
  "break" -> tkKwBreak
  "class" -> tkKwClass
  "continue" -> tkKwContinue
  "def" -> tkKwDef
  "del" -> tkKwDel
  "elif" -> tkKwElif
  "else" -> tkKwElse
  "except" -> tkKwExcept
  "finally" -> tkKwFinally
  "for" -> tkKwFor
  "from" -> tkKwFrom
  "global" -> tkKwGlobal
  "if" -> tkKwIf
  "import" -> tkKwImport
  "in" -> tkKwIn
  "is" -> tkKwIs
  "lambda" -> tkKwLambda
  "nonlocal" -> tkKwNonlocal
  "not" -> tkKwNot
  "or" -> tkKwOr
  "pass" -> tkKwPass
  "raise" -> tkKwRaise
  "return" -> tkKwReturn
  "try" -> tkKwTry
  "while" -> tkKwWhile
  "with" -> tkKwWith
  "yield" -> tkKwYield
  _ -> tkIdent
