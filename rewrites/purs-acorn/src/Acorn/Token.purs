module Acorn.Token where

import Prelude

import Data.Char (toCharCode)
import Data.Enum (toEnum)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU

-- Token kind constants (unboxed Ints)

tkEof :: Int
tkEof = 0

tkIdent :: Int
tkIdent = 1

tkPrivateId :: Int
tkPrivateId = 2

tkNum :: Int
tkNum = 3

tkBigInt :: Int
tkBigInt = 4

tkStr :: Int
tkStr = 5

tkRegexp :: Int
tkRegexp = 6

tkBackQuote :: Int
tkBackQuote = 7

-- Reserved keywords (contiguous range 10..46)

tkBreak :: Int
tkBreak = 10

tkCase :: Int
tkCase = 11

tkCatch :: Int
tkCatch = 12

tkClass :: Int
tkClass = 13

tkConst :: Int
tkConst = 14

tkContinue :: Int
tkContinue = 15

tkDebugger :: Int
tkDebugger = 16

tkDefault :: Int
tkDefault = 17

tkDelete :: Int
tkDelete = 18

tkDo :: Int
tkDo = 19

tkElse :: Int
tkElse = 20

tkExport :: Int
tkExport = 21

tkExtends :: Int
tkExtends = 22

tkFalse :: Int
tkFalse = 23

tkFinally :: Int
tkFinally = 24

tkFor :: Int
tkFor = 25

tkFunction :: Int
tkFunction = 26

tkIf :: Int
tkIf = 27

tkImport :: Int
tkImport = 28

tkIn :: Int
tkIn = 29

tkInstanceof :: Int
tkInstanceof = 30

tkNew :: Int
tkNew = 31

tkNull :: Int
tkNull = 32

tkReturn :: Int
tkReturn = 33

tkSuper :: Int
tkSuper = 34

tkSwitch :: Int
tkSwitch = 35

tkThis :: Int
tkThis = 36

tkThrow :: Int
tkThrow = 37

tkTrue :: Int
tkTrue = 38

tkTry :: Int
tkTry = 39

tkTypeof :: Int
tkTypeof = 40

tkVar :: Int
tkVar = 41

tkVoid :: Int
tkVoid = 42

tkWhile :: Int
tkWhile = 43

tkWith :: Int
tkWith = 44

tkYield :: Int
tkYield = 45

tkAwait :: Int
tkAwait = 46

-- Delimiters and punctuators

tkLBrace :: Int
tkLBrace = 50

tkRBrace :: Int
tkRBrace = 51

tkLParen :: Int
tkLParen = 52

tkRParen :: Int
tkRParen = 53

tkLBracket :: Int
tkLBracket = 54

tkRBracket :: Int
tkRBracket = 55

tkSemi :: Int
tkSemi = 56

tkComma :: Int
tkComma = 57

tkColon :: Int
tkColon = 58

tkQuestion :: Int
tkQuestion = 59

tkDot :: Int
tkDot = 60

tkEllipsis :: Int
tkEllipsis = 61

tkQuestionDot :: Int
tkQuestionDot = 62

tkArrow :: Int
tkArrow = 63

tkBang :: Int
tkBang = 64

tkTilde :: Int
tkTilde = 65

tkPlusPlus :: Int
tkPlusPlus = 66

tkMinusMinus :: Int
tkMinusMinus = 67

-- Binary and logical operators (contiguous 70..92)

tkNullish :: Int
tkNullish = 70

tkPipePipe :: Int
tkPipePipe = 71

tkAmpAmp :: Int
tkAmpAmp = 72

tkPipe :: Int
tkPipe = 73

tkCaret :: Int
tkCaret = 74

tkAmp :: Int
tkAmp = 75

tkEqEq :: Int
tkEqEq = 76

tkBangEq :: Int
tkBangEq = 77

tkEqEqEq :: Int
tkEqEqEq = 78

tkBangEqEq :: Int
tkBangEqEq = 79

tkLt :: Int
tkLt = 80

tkGt :: Int
tkGt = 81

tkLtEq :: Int
tkLtEq = 82

tkGtEq :: Int
tkGtEq = 83

tkLShift :: Int
tkLShift = 84

tkRShift :: Int
tkRShift = 85

tkURShift :: Int
tkURShift = 86

tkPlus :: Int
tkPlus = 87

tkMinus :: Int
tkMinus = 88

tkStar :: Int
tkStar = 89

tkSlash :: Int
tkSlash = 90

tkPercent :: Int
tkPercent = 91

tkStarStar :: Int
tkStarStar = 92

-- Assignment operators (contiguous 95..110)

tkEq :: Int
tkEq = 95

tkPlusEq :: Int
tkPlusEq = 96

tkMinusEq :: Int
tkMinusEq = 97

tkStarEq :: Int
tkStarEq = 98

tkSlashEq :: Int
tkSlashEq = 99

tkPercentEq :: Int
tkPercentEq = 100

tkStarStarEq :: Int
tkStarStarEq = 101

tkLShiftEq :: Int
tkLShiftEq = 102

tkRShiftEq :: Int
tkRShiftEq = 103

tkURShiftEq :: Int
tkURShiftEq = 104

tkAmpEq :: Int
tkAmpEq = 105

tkCaretEq :: Int
tkCaretEq = 106

tkPipeEq :: Int
tkPipeEq = 107

tkAmpAmpEq :: Int
tkAmpAmpEq = 108

tkPipePipeEq :: Int
tkPipePipeEq = 109

tkNullishEq :: Int
tkNullishEq = 110

-- Contextual keyword tags stored in tokExtra when tokKind == tkIdent

cwNone :: Int
cwNone = 0

cwEsc :: Int
cwEsc = 1

cwLet :: Int
cwLet = 2

cwAsync :: Int
cwAsync = 3

cwOf :: Int
cwOf = 4

cwFrom :: Int
cwFrom = 5

cwAs :: Int
cwAs = 6

cwStatic :: Int
cwStatic = 7

cwGet :: Int
cwGet = 8

cwSet :: Int
cwSet = 9

cwMeta :: Int
cwMeta = 10

cwTarget :: Int
cwTarget = 11

cwConstructor :: Int
cwConstructor = 12

-- Token predicates

isKeyword :: Int -> Boolean
isKeyword tk = tk >= 10 && tk <= 46

isIdentOrKeyword :: Int -> Boolean
isIdentOrKeyword tk = tk == 1 || (tk >= 10 && tk <= 46)

isAssignOp :: Int -> Boolean
isAssignOp tk = tk >= 95 && tk <= 110

isLogicalOp :: Int -> Boolean
isLogicalOp tk = tk >= 70 && tk <= 72

binPrec :: Int -> Boolean -> Int
binPrec tk allowIn =
  if tk >= tkNullish then
    if tk <= tkStarStar then
      if tk <= tkBangEqEq then
        if tk <= tkAmp then
          if tk <= tkPipePipe then 1 else tk - 70
        else 6
      else if tk <= tkURShift then
        if tk <= tkGtEq then 7 else 8
      else if tk <= tkMinus then 9
      else if tk <= tkPercent then 10
      else 11
    else 0
  else if tk == tkInstanceof then 7
  else if tk == tkIn then if allowIn then 7 else 0
  else 0

opToString :: Int -> String
opToString op = case op of
  18 -> "delete"
  29 -> "in"
  30 -> "instanceof"
  40 -> "typeof"
  42 -> "void"
  64 -> "!"
  65 -> "~"
  66 -> "++"
  67 -> "--"
  70 -> "??"
  71 -> "||"
  72 -> "&&"
  73 -> "|"
  74 -> "^"
  75 -> "&"
  76 -> "=="
  77 -> "!="
  78 -> "==="
  79 -> "!=="
  80 -> "<"
  81 -> ">"
  82 -> "<="
  83 -> ">="
  84 -> "<<"
  85 -> ">>"
  86 -> ">>>"
  87 -> "+"
  88 -> "-"
  89 -> "*"
  90 -> "/"
  91 -> "%"
  92 -> "**"
  95 -> "="
  96 -> "+="
  97 -> "-="
  98 -> "*="
  99 -> "/="
  100 -> "%="
  101 -> "**="
  102 -> "<<="
  103 -> ">>="
  104 -> ">>>="
  105 -> "&="
  106 -> "^="
  107 -> "|="
  108 -> "&&="
  109 -> "||="
  110 -> "??="
  _ -> "?"

-- Character code helpers (used by Acorn.Ast / Acorn.Json outside hot loop)

charCodeAt :: String -> Int -> Int
charCodeAt s i = case SCU.charAt i s of
  Just c -> toCharCode c
  Nothing -> -1

codeUnitToString :: Int -> String
codeUnitToString c = case toEnum c of
  Just ch -> SCU.singleton ch
  Nothing -> ""

isLineTerminator :: Int -> Boolean
isLineTerminator c = c == 10 || c == 13 || c == 0x2028 || c == 0x2029

isNonAsciiSpace :: Int -> Boolean
isNonAsciiSpace c =
  c == 0x00A0
    || c == 0xFEFF
    || c == 0x1680
    || (c >= 0x2000 && c <= 0x200A)
    || c == 0x2028
    || c == 0x2029
    || c == 0x202F
    || c == 0x205F
    || c == 0x3000

isAsciiIdentStart :: Int -> Boolean
isAsciiIdentStart c =
  (c >= 97 && c <= 122)
    || (c >= 65 && c <= 90)
    || c == 95
    || c == 36

isAsciiIdentPart :: Int -> Boolean
isAsciiIdentPart c =
  (c >= 97 && c <= 122)
    || (c >= 65 && c <= 90)
    || (c >= 48 && c <= 57)
    || c == 95
    || c == 36

isIdentStart :: Int -> Boolean
isIdentStart c =
  isAsciiIdentStart c || (c >= 0x80 && not (isNonAsciiSpace c))

isIdentPart :: Int -> Boolean
isIdentPart c =
  isAsciiIdentPart c || (c >= 0x80 && not (isNonAsciiSpace c))

isDigit :: Int -> Boolean
isDigit c = c >= 48 && c <= 57

isHexDigit :: Int -> Boolean
isHexDigit c =
  (c >= 48 && c <= 57)
    || (c >= 65 && c <= 70)
    || (c >= 97 && c <= 102)

hexVal :: Int -> Int
hexVal c
  | c >= 48 && c <= 57 = c - 48
  | c >= 65 && c <= 70 = c - 55
  | c >= 97 && c <= 102 = c - 87
  | otherwise = -1
