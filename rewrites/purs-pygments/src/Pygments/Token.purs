module Pygments.Token
  ( TokenType(..)
  , Token
  , tokenCount
  , tokToId
  , idToTok
  , shortClass
  , shortClassById
  , tokenName
  , parentToken
  , isTokenSubtype
  , stringToTokenType
  , tidToken
  , tidText
  , tidWhitespace
  , tidEscape
  , tidError
  , tidOther
  , tidKeyword
  , tidKeywordConstant
  , tidKeywordDeclaration
  , tidKeywordNamespace
  , tidKeywordPseudo
  , tidKeywordReserved
  , tidKeywordType
  , tidName
  , tidNameAttribute
  , tidNameBuiltin
  , tidNameBuiltinPseudo
  , tidNameClass
  , tidNameConstant
  , tidNameDecorator
  , tidNameEntity
  , tidNameException
  , tidNameFunction
  , tidNameFunctionMagic
  , tidNameProperty
  , tidNameLabel
  , tidNameNamespace
  , tidNameOther
  , tidNameTag
  , tidNameVariable
  , tidNameVariableClass
  , tidNameVariableGlobal
  , tidNameVariableInstance
  , tidNameVariableMagic
  , tidLiteral
  , tidLiteralDate
  , tidString
  , tidStringAffix
  , tidStringBacktick
  , tidStringChar
  , tidStringDelimiter
  , tidStringDoc
  , tidStringDouble
  , tidStringEscape
  , tidStringHeredoc
  , tidStringInterpol
  , tidStringOther
  , tidStringRegex
  , tidStringSingle
  , tidStringSymbol
  , tidNumber
  , tidNumberBin
  , tidNumberFloat
  , tidNumberHex
  , tidNumberInteger
  , tidNumberIntegerLong
  , tidNumberOct
  , tidOperator
  , tidOperatorWord
  , tidPunctuation
  , tidPunctuationMarker
  , tidComment
  , tidCommentHashbang
  , tidCommentMultiline
  , tidCommentPreproc
  , tidCommentPreprocFile
  , tidCommentSingle
  , tidCommentSpecial
  , tidGeneric
  , tidGenericDeleted
  , tidGenericEmph
  , tidGenericError
  , tidGenericHeading
  , tidGenericInserted
  , tidGenericOutput
  , tidGenericPrompt
  , tidGenericStrong
  , tidGenericSubheading
  , tidGenericEmphStrong
  , tidGenericTraceback
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Partial.Unsafe (unsafePartial)

-- | Standard Pygments 2.21.1 token hierarchy (matching pygments.token.STANDARD_TYPES).
data TokenType
  = TokToken
  | TokText
  | TokWhitespace
  | TokEscape
  | TokError
  | TokOther
  | TokKeyword
  | TokKeywordConstant
  | TokKeywordDeclaration
  | TokKeywordNamespace
  | TokKeywordPseudo
  | TokKeywordReserved
  | TokKeywordType
  | TokName
  | TokNameAttribute
  | TokNameBuiltin
  | TokNameBuiltinPseudo
  | TokNameClass
  | TokNameConstant
  | TokNameDecorator
  | TokNameEntity
  | TokNameException
  | TokNameFunction
  | TokNameFunctionMagic
  | TokNameProperty
  | TokNameLabel
  | TokNameNamespace
  | TokNameOther
  | TokNameTag
  | TokNameVariable
  | TokNameVariableClass
  | TokNameVariableGlobal
  | TokNameVariableInstance
  | TokNameVariableMagic
  | TokLiteral
  | TokLiteralDate
  | TokString
  | TokStringAffix
  | TokStringBacktick
  | TokStringChar
  | TokStringDelimiter
  | TokStringDoc
  | TokStringDouble
  | TokStringEscape
  | TokStringHeredoc
  | TokStringInterpol
  | TokStringOther
  | TokStringRegex
  | TokStringSingle
  | TokStringSymbol
  | TokNumber
  | TokNumberBin
  | TokNumberFloat
  | TokNumberHex
  | TokNumberInteger
  | TokNumberIntegerLong
  | TokNumberOct
  | TokOperator
  | TokOperatorWord
  | TokPunctuation
  | TokPunctuationMarker
  | TokComment
  | TokCommentHashbang
  | TokCommentMultiline
  | TokCommentPreproc
  | TokCommentPreprocFile
  | TokCommentSingle
  | TokCommentSpecial
  | TokGeneric
  | TokGenericDeleted
  | TokGenericEmph
  | TokGenericError
  | TokGenericHeading
  | TokGenericInserted
  | TokGenericOutput
  | TokGenericPrompt
  | TokGenericStrong
  | TokGenericSubheading
  | TokGenericEmphStrong
  | TokGenericTraceback

derive instance eqTokenType :: Eq TokenType
derive instance ordTokenType :: Ord TokenType

instance showTokenType :: Show TokenType where
  show = tokenName

type Token =
  { tokenType :: TokenType
  , value :: String
  }

tokenCount :: Int
tokenCount = 80

-- Compact unboxed token IDs used on the zero-allocation streaming hot path.
tidToken :: Int
tidToken = 0

tidText :: Int
tidText = 1

tidWhitespace :: Int
tidWhitespace = 2

tidEscape :: Int
tidEscape = 3

tidError :: Int
tidError = 4

tidOther :: Int
tidOther = 5

tidKeyword :: Int
tidKeyword = 6

tidKeywordConstant :: Int
tidKeywordConstant = 7

tidKeywordDeclaration :: Int
tidKeywordDeclaration = 8

tidKeywordNamespace :: Int
tidKeywordNamespace = 9

tidKeywordPseudo :: Int
tidKeywordPseudo = 10

tidKeywordReserved :: Int
tidKeywordReserved = 11

tidKeywordType :: Int
tidKeywordType = 12

tidName :: Int
tidName = 13

tidNameAttribute :: Int
tidNameAttribute = 14

tidNameBuiltin :: Int
tidNameBuiltin = 15

tidNameBuiltinPseudo :: Int
tidNameBuiltinPseudo = 16

tidNameClass :: Int
tidNameClass = 17

tidNameConstant :: Int
tidNameConstant = 18

tidNameDecorator :: Int
tidNameDecorator = 19

tidNameEntity :: Int
tidNameEntity = 20

tidNameException :: Int
tidNameException = 21

tidNameFunction :: Int
tidNameFunction = 22

tidNameFunctionMagic :: Int
tidNameFunctionMagic = 23

tidNameProperty :: Int
tidNameProperty = 24

tidNameLabel :: Int
tidNameLabel = 25

tidNameNamespace :: Int
tidNameNamespace = 26

tidNameOther :: Int
tidNameOther = 27

tidNameTag :: Int
tidNameTag = 28

tidNameVariable :: Int
tidNameVariable = 29

tidNameVariableClass :: Int
tidNameVariableClass = 30

tidNameVariableGlobal :: Int
tidNameVariableGlobal = 31

tidNameVariableInstance :: Int
tidNameVariableInstance = 32

tidNameVariableMagic :: Int
tidNameVariableMagic = 33

tidLiteral :: Int
tidLiteral = 34

tidLiteralDate :: Int
tidLiteralDate = 35

tidString :: Int
tidString = 36

tidStringAffix :: Int
tidStringAffix = 37

tidStringBacktick :: Int
tidStringBacktick = 38

tidStringChar :: Int
tidStringChar = 39

tidStringDelimiter :: Int
tidStringDelimiter = 40

tidStringDoc :: Int
tidStringDoc = 41

tidStringDouble :: Int
tidStringDouble = 42

tidStringEscape :: Int
tidStringEscape = 43

tidStringHeredoc :: Int
tidStringHeredoc = 44

tidStringInterpol :: Int
tidStringInterpol = 45

tidStringOther :: Int
tidStringOther = 46

tidStringRegex :: Int
tidStringRegex = 47

tidStringSingle :: Int
tidStringSingle = 48

tidStringSymbol :: Int
tidStringSymbol = 49

tidNumber :: Int
tidNumber = 50

tidNumberBin :: Int
tidNumberBin = 51

tidNumberFloat :: Int
tidNumberFloat = 52

tidNumberHex :: Int
tidNumberHex = 53

tidNumberInteger :: Int
tidNumberInteger = 54

tidNumberIntegerLong :: Int
tidNumberIntegerLong = 55

tidNumberOct :: Int
tidNumberOct = 56

tidOperator :: Int
tidOperator = 57

tidOperatorWord :: Int
tidOperatorWord = 58

tidPunctuation :: Int
tidPunctuation = 59

tidPunctuationMarker :: Int
tidPunctuationMarker = 60

tidComment :: Int
tidComment = 61

tidCommentHashbang :: Int
tidCommentHashbang = 62

tidCommentMultiline :: Int
tidCommentMultiline = 63

tidCommentPreproc :: Int
tidCommentPreproc = 64

tidCommentPreprocFile :: Int
tidCommentPreprocFile = 65

tidCommentSingle :: Int
tidCommentSingle = 66

tidCommentSpecial :: Int
tidCommentSpecial = 67

tidGeneric :: Int
tidGeneric = 68

tidGenericDeleted :: Int
tidGenericDeleted = 69

tidGenericEmph :: Int
tidGenericEmph = 70

tidGenericError :: Int
tidGenericError = 71

tidGenericHeading :: Int
tidGenericHeading = 72

tidGenericInserted :: Int
tidGenericInserted = 73

tidGenericOutput :: Int
tidGenericOutput = 74

tidGenericPrompt :: Int
tidGenericPrompt = 75

tidGenericStrong :: Int
tidGenericStrong = 76

tidGenericSubheading :: Int
tidGenericSubheading = 77

tidGenericEmphStrong :: Int
tidGenericEmphStrong = 78

tidGenericTraceback :: Int
tidGenericTraceback = 79

tokToId :: TokenType -> Int
tokToId = case _ of
  TokToken -> 0
  TokText -> 1
  TokWhitespace -> 2
  TokEscape -> 3
  TokError -> 4
  TokOther -> 5
  TokKeyword -> 6
  TokKeywordConstant -> 7
  TokKeywordDeclaration -> 8
  TokKeywordNamespace -> 9
  TokKeywordPseudo -> 10
  TokKeywordReserved -> 11
  TokKeywordType -> 12
  TokName -> 13
  TokNameAttribute -> 14
  TokNameBuiltin -> 15
  TokNameBuiltinPseudo -> 16
  TokNameClass -> 17
  TokNameConstant -> 18
  TokNameDecorator -> 19
  TokNameEntity -> 20
  TokNameException -> 21
  TokNameFunction -> 22
  TokNameFunctionMagic -> 23
  TokNameProperty -> 24
  TokNameLabel -> 25
  TokNameNamespace -> 26
  TokNameOther -> 27
  TokNameTag -> 28
  TokNameVariable -> 29
  TokNameVariableClass -> 30
  TokNameVariableGlobal -> 31
  TokNameVariableInstance -> 32
  TokNameVariableMagic -> 33
  TokLiteral -> 34
  TokLiteralDate -> 35
  TokString -> 36
  TokStringAffix -> 37
  TokStringBacktick -> 38
  TokStringChar -> 39
  TokStringDelimiter -> 40
  TokStringDoc -> 41
  TokStringDouble -> 42
  TokStringEscape -> 43
  TokStringHeredoc -> 44
  TokStringInterpol -> 45
  TokStringOther -> 46
  TokStringRegex -> 47
  TokStringSingle -> 48
  TokStringSymbol -> 49
  TokNumber -> 50
  TokNumberBin -> 51
  TokNumberFloat -> 52
  TokNumberHex -> 53
  TokNumberInteger -> 54
  TokNumberIntegerLong -> 55
  TokNumberOct -> 56
  TokOperator -> 57
  TokOperatorWord -> 58
  TokPunctuation -> 59
  TokPunctuationMarker -> 60
  TokComment -> 61
  TokCommentHashbang -> 62
  TokCommentMultiline -> 63
  TokCommentPreproc -> 64
  TokCommentPreprocFile -> 65
  TokCommentSingle -> 66
  TokCommentSpecial -> 67
  TokGeneric -> 68
  TokGenericDeleted -> 69
  TokGenericEmph -> 70
  TokGenericError -> 71
  TokGenericHeading -> 72
  TokGenericInserted -> 73
  TokGenericOutput -> 74
  TokGenericPrompt -> 75
  TokGenericStrong -> 76
  TokGenericSubheading -> 77
  TokGenericEmphStrong -> 78
  TokGenericTraceback -> 79

allTokens :: Array TokenType
allTokens =
  [ TokToken
  , TokText
  , TokWhitespace
  , TokEscape
  , TokError
  , TokOther
  , TokKeyword
  , TokKeywordConstant
  , TokKeywordDeclaration
  , TokKeywordNamespace
  , TokKeywordPseudo
  , TokKeywordReserved
  , TokKeywordType
  , TokName
  , TokNameAttribute
  , TokNameBuiltin
  , TokNameBuiltinPseudo
  , TokNameClass
  , TokNameConstant
  , TokNameDecorator
  , TokNameEntity
  , TokNameException
  , TokNameFunction
  , TokNameFunctionMagic
  , TokNameProperty
  , TokNameLabel
  , TokNameNamespace
  , TokNameOther
  , TokNameTag
  , TokNameVariable
  , TokNameVariableClass
  , TokNameVariableGlobal
  , TokNameVariableInstance
  , TokNameVariableMagic
  , TokLiteral
  , TokLiteralDate
  , TokString
  , TokStringAffix
  , TokStringBacktick
  , TokStringChar
  , TokStringDelimiter
  , TokStringDoc
  , TokStringDouble
  , TokStringEscape
  , TokStringHeredoc
  , TokStringInterpol
  , TokStringOther
  , TokStringRegex
  , TokStringSingle
  , TokStringSymbol
  , TokNumber
  , TokNumberBin
  , TokNumberFloat
  , TokNumberHex
  , TokNumberInteger
  , TokNumberIntegerLong
  , TokNumberOct
  , TokOperator
  , TokOperatorWord
  , TokPunctuation
  , TokPunctuationMarker
  , TokComment
  , TokCommentHashbang
  , TokCommentMultiline
  , TokCommentPreproc
  , TokCommentPreprocFile
  , TokCommentSingle
  , TokCommentSpecial
  , TokGeneric
  , TokGenericDeleted
  , TokGenericEmph
  , TokGenericError
  , TokGenericHeading
  , TokGenericInserted
  , TokGenericOutput
  , TokGenericPrompt
  , TokGenericStrong
  , TokGenericSubheading
  , TokGenericEmphStrong
  , TokGenericTraceback
  ]

idToTok :: Int -> TokenType
idToTok i =
  if i >= 0 && i < tokenCount then unsafePartial (Array.unsafeIndex allTokens i)
  else TokToken

shortClassTable :: Array String
shortClassTable =
  [ ""
  , ""
  , "w"
  , "esc"
  , "err"
  , "x"
  , "k"
  , "kc"
  , "kd"
  , "kn"
  , "kp"
  , "kr"
  , "kt"
  , "n"
  , "na"
  , "nb"
  , "bp"
  , "nc"
  , "no"
  , "nd"
  , "ni"
  , "ne"
  , "nf"
  , "fm"
  , "py"
  , "nl"
  , "nn"
  , "nx"
  , "nt"
  , "nv"
  , "vc"
  , "vg"
  , "vi"
  , "vm"
  , "l"
  , "ld"
  , "s"
  , "sa"
  , "sb"
  , "sc"
  , "dl"
  , "sd"
  , "s2"
  , "se"
  , "sh"
  , "si"
  , "sx"
  , "sr"
  , "s1"
  , "ss"
  , "m"
  , "mb"
  , "mf"
  , "mh"
  , "mi"
  , "il"
  , "mo"
  , "o"
  , "ow"
  , "p"
  , "pm"
  , "c"
  , "ch"
  , "cm"
  , "cp"
  , "cpf"
  , "c1"
  , "cs"
  , "g"
  , "gd"
  , "ge"
  , "gr"
  , "gh"
  , "gi"
  , "go"
  , "gp"
  , "gs"
  , "gu"
  , "ges"
  , "gt"
  ]

shortClassById :: Int -> String
shortClassById i =
  if i >= 0 && i < tokenCount then unsafePartial (Array.unsafeIndex shortClassTable i)
  else ""

shortClass :: TokenType -> String
shortClass t = shortClassById (tokToId t)

tokenName :: TokenType -> String
tokenName = case _ of
  TokToken -> "Token"
  TokText -> "Token.Text"
  TokWhitespace -> "Token.Text.Whitespace"
  TokEscape -> "Token.Escape"
  TokError -> "Token.Error"
  TokOther -> "Token.Other"
  TokKeyword -> "Token.Keyword"
  TokKeywordConstant -> "Token.Keyword.Constant"
  TokKeywordDeclaration -> "Token.Keyword.Declaration"
  TokKeywordNamespace -> "Token.Keyword.Namespace"
  TokKeywordPseudo -> "Token.Keyword.Pseudo"
  TokKeywordReserved -> "Token.Keyword.Reserved"
  TokKeywordType -> "Token.Keyword.Type"
  TokName -> "Token.Name"
  TokNameAttribute -> "Token.Name.Attribute"
  TokNameBuiltin -> "Token.Name.Builtin"
  TokNameBuiltinPseudo -> "Token.Name.Builtin.Pseudo"
  TokNameClass -> "Token.Name.Class"
  TokNameConstant -> "Token.Name.Constant"
  TokNameDecorator -> "Token.Name.Decorator"
  TokNameEntity -> "Token.Name.Entity"
  TokNameException -> "Token.Name.Exception"
  TokNameFunction -> "Token.Name.Function"
  TokNameFunctionMagic -> "Token.Name.Function.Magic"
  TokNameProperty -> "Token.Name.Property"
  TokNameLabel -> "Token.Name.Label"
  TokNameNamespace -> "Token.Name.Namespace"
  TokNameOther -> "Token.Name.Other"
  TokNameTag -> "Token.Name.Tag"
  TokNameVariable -> "Token.Name.Variable"
  TokNameVariableClass -> "Token.Name.Variable.Class"
  TokNameVariableGlobal -> "Token.Name.Variable.Global"
  TokNameVariableInstance -> "Token.Name.Variable.Instance"
  TokNameVariableMagic -> "Token.Name.Variable.Magic"
  TokLiteral -> "Token.Literal"
  TokLiteralDate -> "Token.Literal.Date"
  TokString -> "Token.Literal.String"
  TokStringAffix -> "Token.Literal.String.Affix"
  TokStringBacktick -> "Token.Literal.String.Backtick"
  TokStringChar -> "Token.Literal.String.Char"
  TokStringDelimiter -> "Token.Literal.String.Delimiter"
  TokStringDoc -> "Token.Literal.String.Doc"
  TokStringDouble -> "Token.Literal.String.Double"
  TokStringEscape -> "Token.Literal.String.Escape"
  TokStringHeredoc -> "Token.Literal.String.Heredoc"
  TokStringInterpol -> "Token.Literal.String.Interpol"
  TokStringOther -> "Token.Literal.String.Other"
  TokStringRegex -> "Token.Literal.String.Regex"
  TokStringSingle -> "Token.Literal.String.Single"
  TokStringSymbol -> "Token.Literal.String.Symbol"
  TokNumber -> "Token.Literal.Number"
  TokNumberBin -> "Token.Literal.Number.Bin"
  TokNumberFloat -> "Token.Literal.Number.Float"
  TokNumberHex -> "Token.Literal.Number.Hex"
  TokNumberInteger -> "Token.Literal.Number.Integer"
  TokNumberIntegerLong -> "Token.Literal.Number.Integer.Long"
  TokNumberOct -> "Token.Literal.Number.Oct"
  TokOperator -> "Token.Operator"
  TokOperatorWord -> "Token.Operator.Word"
  TokPunctuation -> "Token.Punctuation"
  TokPunctuationMarker -> "Token.Punctuation.Marker"
  TokComment -> "Token.Comment"
  TokCommentHashbang -> "Token.Comment.Hashbang"
  TokCommentMultiline -> "Token.Comment.Multiline"
  TokCommentPreproc -> "Token.Comment.Preproc"
  TokCommentPreprocFile -> "Token.Comment.PreprocFile"
  TokCommentSingle -> "Token.Comment.Single"
  TokCommentSpecial -> "Token.Comment.Special"
  TokGeneric -> "Token.Generic"
  TokGenericDeleted -> "Token.Generic.Deleted"
  TokGenericEmph -> "Token.Generic.Emph"
  TokGenericError -> "Token.Generic.Error"
  TokGenericHeading -> "Token.Generic.Heading"
  TokGenericInserted -> "Token.Generic.Inserted"
  TokGenericOutput -> "Token.Generic.Output"
  TokGenericPrompt -> "Token.Generic.Prompt"
  TokGenericStrong -> "Token.Generic.Strong"
  TokGenericSubheading -> "Token.Generic.Subheading"
  TokGenericEmphStrong -> "Token.Generic.EmphStrong"
  TokGenericTraceback -> "Token.Generic.Traceback"

parentToken :: TokenType -> Maybe TokenType
parentToken = case _ of
  TokToken -> Nothing
  TokText -> Just TokToken
  TokWhitespace -> Just TokText
  TokEscape -> Just TokToken
  TokError -> Just TokToken
  TokOther -> Just TokToken
  TokKeyword -> Just TokToken
  TokKeywordConstant -> Just TokKeyword
  TokKeywordDeclaration -> Just TokKeyword
  TokKeywordNamespace -> Just TokKeyword
  TokKeywordPseudo -> Just TokKeyword
  TokKeywordReserved -> Just TokKeyword
  TokKeywordType -> Just TokKeyword
  TokName -> Just TokToken
  TokNameAttribute -> Just TokName
  TokNameBuiltin -> Just TokName
  TokNameBuiltinPseudo -> Just TokNameBuiltin
  TokNameClass -> Just TokName
  TokNameConstant -> Just TokName
  TokNameDecorator -> Just TokName
  TokNameEntity -> Just TokName
  TokNameException -> Just TokName
  TokNameFunction -> Just TokName
  TokNameFunctionMagic -> Just TokNameFunction
  TokNameProperty -> Just TokName
  TokNameLabel -> Just TokName
  TokNameNamespace -> Just TokName
  TokNameOther -> Just TokName
  TokNameTag -> Just TokName
  TokNameVariable -> Just TokName
  TokNameVariableClass -> Just TokNameVariable
  TokNameVariableGlobal -> Just TokNameVariable
  TokNameVariableInstance -> Just TokNameVariable
  TokNameVariableMagic -> Just TokNameVariable
  TokLiteral -> Just TokToken
  TokLiteralDate -> Just TokLiteral
  TokString -> Just TokLiteral
  TokStringAffix -> Just TokString
  TokStringBacktick -> Just TokString
  TokStringChar -> Just TokString
  TokStringDelimiter -> Just TokString
  TokStringDoc -> Just TokString
  TokStringDouble -> Just TokString
  TokStringEscape -> Just TokString
  TokStringHeredoc -> Just TokString
  TokStringInterpol -> Just TokString
  TokStringOther -> Just TokString
  TokStringRegex -> Just TokString
  TokStringSingle -> Just TokString
  TokStringSymbol -> Just TokString
  TokNumber -> Just TokLiteral
  TokNumberBin -> Just TokNumber
  TokNumberFloat -> Just TokNumber
  TokNumberHex -> Just TokNumber
  TokNumberInteger -> Just TokNumber
  TokNumberIntegerLong -> Just TokNumberInteger
  TokNumberOct -> Just TokNumber
  TokOperator -> Just TokToken
  TokOperatorWord -> Just TokOperator
  TokPunctuation -> Just TokToken
  TokPunctuationMarker -> Just TokPunctuation
  TokComment -> Just TokToken
  TokCommentHashbang -> Just TokComment
  TokCommentMultiline -> Just TokComment
  TokCommentPreproc -> Just TokComment
  TokCommentPreprocFile -> Just TokComment
  TokCommentSingle -> Just TokComment
  TokCommentSpecial -> Just TokComment
  TokGeneric -> Just TokToken
  TokGenericDeleted -> Just TokGeneric
  TokGenericEmph -> Just TokGeneric
  TokGenericError -> Just TokGeneric
  TokGenericHeading -> Just TokGeneric
  TokGenericInserted -> Just TokGeneric
  TokGenericOutput -> Just TokGeneric
  TokGenericPrompt -> Just TokGeneric
  TokGenericStrong -> Just TokGeneric
  TokGenericSubheading -> Just TokGeneric
  TokGenericEmphStrong -> Just TokGeneric
  TokGenericTraceback -> Just TokGeneric

-- | Return true if `sub` is equal to or a descendant of `anc`.
isTokenSubtype :: TokenType -> TokenType -> Boolean
isTokenSubtype sub anc
  | sub == anc = true
  | otherwise = case parentToken sub of
      Nothing -> false
      Just p -> isTokenSubtype p anc

-- | Parse standard Pygments token names (with or without leading "Token.").
stringToTokenType :: String -> TokenType
stringToTokenType = case _ of
  "" -> TokToken
  "Token" -> TokToken
  "Text" -> TokText
  "Token.Text" -> TokText
  "Whitespace" -> TokWhitespace
  "Text.Whitespace" -> TokWhitespace
  "Token.Text.Whitespace" -> TokWhitespace
  "Escape" -> TokEscape
  "Token.Escape" -> TokEscape
  "Error" -> TokError
  "Token.Error" -> TokError
  "Other" -> TokOther
  "Token.Other" -> TokOther
  "Keyword" -> TokKeyword
  "Token.Keyword" -> TokKeyword
  "Keyword.Constant" -> TokKeywordConstant
  "Token.Keyword.Constant" -> TokKeywordConstant
  "Keyword.Declaration" -> TokKeywordDeclaration
  "Token.Keyword.Declaration" -> TokKeywordDeclaration
  "Keyword.Namespace" -> TokKeywordNamespace
  "Token.Keyword.Namespace" -> TokKeywordNamespace
  "Keyword.Pseudo" -> TokKeywordPseudo
  "Token.Keyword.Pseudo" -> TokKeywordPseudo
  "Keyword.Reserved" -> TokKeywordReserved
  "Token.Keyword.Reserved" -> TokKeywordReserved
  "Keyword.Type" -> TokKeywordType
  "Token.Keyword.Type" -> TokKeywordType
  "Name" -> TokName
  "Token.Name" -> TokName
  "Name.Attribute" -> TokNameAttribute
  "Token.Name.Attribute" -> TokNameAttribute
  "Name.Builtin" -> TokNameBuiltin
  "Token.Name.Builtin" -> TokNameBuiltin
  "Name.Builtin.Pseudo" -> TokNameBuiltinPseudo
  "Token.Name.Builtin.Pseudo" -> TokNameBuiltinPseudo
  "Name.Class" -> TokNameClass
  "Token.Name.Class" -> TokNameClass
  "Name.Constant" -> TokNameConstant
  "Token.Name.Constant" -> TokNameConstant
  "Name.Decorator" -> TokNameDecorator
  "Token.Name.Decorator" -> TokNameDecorator
  "Name.Entity" -> TokNameEntity
  "Token.Name.Entity" -> TokNameEntity
  "Name.Exception" -> TokNameException
  "Token.Name.Exception" -> TokNameException
  "Name.Function" -> TokNameFunction
  "Token.Name.Function" -> TokNameFunction
  "Name.Function.Magic" -> TokNameFunctionMagic
  "Token.Name.Function.Magic" -> TokNameFunctionMagic
  "Name.Property" -> TokNameProperty
  "Token.Name.Property" -> TokNameProperty
  "Name.Label" -> TokNameLabel
  "Token.Name.Label" -> TokNameLabel
  "Name.Namespace" -> TokNameNamespace
  "Token.Name.Namespace" -> TokNameNamespace
  "Name.Other" -> TokNameOther
  "Token.Name.Other" -> TokNameOther
  "Name.Tag" -> TokNameTag
  "Token.Name.Tag" -> TokNameTag
  "Name.Variable" -> TokNameVariable
  "Token.Name.Variable" -> TokNameVariable
  "Name.Variable.Class" -> TokNameVariableClass
  "Token.Name.Variable.Class" -> TokNameVariableClass
  "Name.Variable.Global" -> TokNameVariableGlobal
  "Token.Name.Variable.Global" -> TokNameVariableGlobal
  "Name.Variable.Instance" -> TokNameVariableInstance
  "Token.Name.Variable.Instance" -> TokNameVariableInstance
  "Name.Variable.Magic" -> TokNameVariableMagic
  "Token.Name.Variable.Magic" -> TokNameVariableMagic
  "Literal" -> TokLiteral
  "Token.Literal" -> TokLiteral
  "Literal.Date" -> TokLiteralDate
  "Token.Literal.Date" -> TokLiteralDate
  "String" -> TokString
  "Literal.String" -> TokString
  "Token.Literal.String" -> TokString
  "String.Affix" -> TokStringAffix
  "Literal.String.Affix" -> TokStringAffix
  "Token.Literal.String.Affix" -> TokStringAffix
  "String.Backtick" -> TokStringBacktick
  "Literal.String.Backtick" -> TokStringBacktick
  "Token.Literal.String.Backtick" -> TokStringBacktick
  "String.Char" -> TokStringChar
  "Literal.String.Char" -> TokStringChar
  "Token.Literal.String.Char" -> TokStringChar
  "String.Delimiter" -> TokStringDelimiter
  "Literal.String.Delimiter" -> TokStringDelimiter
  "Token.Literal.String.Delimiter" -> TokStringDelimiter
  "String.Doc" -> TokStringDoc
  "Literal.String.Doc" -> TokStringDoc
  "Token.Literal.String.Doc" -> TokStringDoc
  "String.Double" -> TokStringDouble
  "Literal.String.Double" -> TokStringDouble
  "Token.Literal.String.Double" -> TokStringDouble
  "String.Escape" -> TokStringEscape
  "Literal.String.Escape" -> TokStringEscape
  "Token.Literal.String.Escape" -> TokStringEscape
  "String.Heredoc" -> TokStringHeredoc
  "Literal.String.Heredoc" -> TokStringHeredoc
  "Token.Literal.String.Heredoc" -> TokStringHeredoc
  "String.Interpol" -> TokStringInterpol
  "Literal.String.Interpol" -> TokStringInterpol
  "Token.Literal.String.Interpol" -> TokStringInterpol
  "String.Other" -> TokStringOther
  "Literal.String.Other" -> TokStringOther
  "Token.Literal.String.Other" -> TokStringOther
  "String.Regex" -> TokStringRegex
  "Literal.String.Regex" -> TokStringRegex
  "Token.Literal.String.Regex" -> TokStringRegex
  "String.Single" -> TokStringSingle
  "Literal.String.Single" -> TokStringSingle
  "Token.Literal.String.Single" -> TokStringSingle
  "String.Symbol" -> TokStringSymbol
  "Literal.String.Symbol" -> TokStringSymbol
  "Token.Literal.String.Symbol" -> TokStringSymbol
  "Number" -> TokNumber
  "Literal.Number" -> TokNumber
  "Token.Literal.Number" -> TokNumber
  "Number.Bin" -> TokNumberBin
  "Literal.Number.Bin" -> TokNumberBin
  "Token.Literal.Number.Bin" -> TokNumberBin
  "Number.Float" -> TokNumberFloat
  "Literal.Number.Float" -> TokNumberFloat
  "Token.Literal.Number.Float" -> TokNumberFloat
  "Number.Hex" -> TokNumberHex
  "Literal.Number.Hex" -> TokNumberHex
  "Token.Literal.Number.Hex" -> TokNumberHex
  "Number.Integer" -> TokNumberInteger
  "Literal.Number.Integer" -> TokNumberInteger
  "Token.Literal.Number.Integer" -> TokNumberInteger
  "Number.Integer.Long" -> TokNumberIntegerLong
  "Literal.Number.Integer.Long" -> TokNumberIntegerLong
  "Token.Literal.Number.Integer.Long" -> TokNumberIntegerLong
  "Number.Oct" -> TokNumberOct
  "Literal.Number.Oct" -> TokNumberOct
  "Token.Literal.Number.Oct" -> TokNumberOct
  "Operator" -> TokOperator
  "Token.Operator" -> TokOperator
  "Operator.Word" -> TokOperatorWord
  "Token.Operator.Word" -> TokOperatorWord
  "Punctuation" -> TokPunctuation
  "Token.Punctuation" -> TokPunctuation
  "Punctuation.Marker" -> TokPunctuationMarker
  "Token.Punctuation.Marker" -> TokPunctuationMarker
  "Comment" -> TokComment
  "Token.Comment" -> TokComment
  "Comment.Hashbang" -> TokCommentHashbang
  "Token.Comment.Hashbang" -> TokCommentHashbang
  "Comment.Multiline" -> TokCommentMultiline
  "Token.Comment.Multiline" -> TokCommentMultiline
  "Comment.Preproc" -> TokCommentPreproc
  "Token.Comment.Preproc" -> TokCommentPreproc
  "Comment.PreprocFile" -> TokCommentPreprocFile
  "Token.Comment.PreprocFile" -> TokCommentPreprocFile
  "Comment.Single" -> TokCommentSingle
  "Token.Comment.Single" -> TokCommentSingle
  "Comment.Special" -> TokCommentSpecial
  "Token.Comment.Special" -> TokCommentSpecial
  "Generic" -> TokGeneric
  "Token.Generic" -> TokGeneric
  "Generic.Deleted" -> TokGenericDeleted
  "Token.Generic.Deleted" -> TokGenericDeleted
  "Generic.Emph" -> TokGenericEmph
  "Token.Generic.Emph" -> TokGenericEmph
  "Generic.Error" -> TokGenericError
  "Token.Generic.Error" -> TokGenericError
  "Generic.Heading" -> TokGenericHeading
  "Token.Generic.Heading" -> TokGenericHeading
  "Generic.Inserted" -> TokGenericInserted
  "Token.Generic.Inserted" -> TokGenericInserted
  "Generic.Output" -> TokGenericOutput
  "Token.Generic.Output" -> TokGenericOutput
  "Generic.Prompt" -> TokGenericPrompt
  "Token.Generic.Prompt" -> TokGenericPrompt
  "Generic.Strong" -> TokGenericStrong
  "Token.Generic.Strong" -> TokGenericStrong
  "Generic.Subheading" -> TokGenericSubheading
  "Token.Generic.Subheading" -> TokGenericSubheading
  "Generic.EmphStrong" -> TokGenericEmphStrong
  "Token.Generic.EmphStrong" -> TokGenericEmphStrong
  "Generic.Traceback" -> TokGenericTraceback
  "Token.Generic.Traceback" -> TokGenericTraceback
  _ -> TokToken
