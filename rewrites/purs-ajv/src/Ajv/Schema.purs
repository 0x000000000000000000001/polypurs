module Ajv.Schema
  ( CompiledSchema(..)
  , CompiledBatch(..)
  , VmPools
  , SchemaNode(..)
  , GeneralSchema(..)
  , ConstEnumSpec(..)
  , NumSpec(..)
  , StrSpec(..)
  , ArrSpec(..)
  , ObjSpec(..)
  , CombSpec(..)
  , PropTable(..)
  , PatProp(..)
  , DepRule(..)
  , MaybeCompiledRegex(..)
  , ValidationError
  , maskNull
  , maskBool
  , maskInt
  , maskNumber
  , maskString
  , maskArray
  , maskObject
  , maskAny
  , flagNumeric
  , flagString
  , flagArray
  , flagObject
  , flagCombinators
  , flagConstEnum
  , flagRef
  , opObjExact
  , opObjSimple
  , opStrLen
  , opStrPat
  , opStrEnum
  , opIntSimple
  , opNumSimple
  , opTypeMask
  , opConst
  , opStrConst
  , opTrue
  , opFalse
  , opArrSimple
  , opOneOfTagged
  , opGeneral
  , opAllOf
  , opAnyOf
  , opOneOf
  , opNot
  , opIfThenElse
  , opObjReqOnly
  , opDepRequired
  , opDepSchema
  , opArrTuple
  , opObjMap
  , opObjClosed
  , opOneOfShape
  , opPrimConst
  , escapeJsonPointerToken
  ) where

import Prelude

import Ajv.Json (JValue)
import Ajv.Regex (CompiledRegex)
import Data.Array as Array
import Data.Enum (fromEnum)
import Data.String.CodePoints as CodePoints
import Partial.Unsafe (unsafePartial)

maskNull :: Int
maskNull = 1

maskBool :: Int
maskBool = 2

maskInt :: Int
maskInt = 4

maskNumber :: Int
maskNumber = 8

maskString :: Int
maskString = 16

maskArray :: Int
maskArray = 32

maskObject :: Int
maskObject = 64

maskAny :: Int
maskAny = 127

flagNumeric :: Int
flagNumeric = 1

flagString :: Int
flagString = 2

flagArray :: Int
flagArray = 4

flagObject :: Int
flagObject = 8

flagCombinators :: Int
flagCombinators = 16

flagConstEnum :: Int
flagConstEnum = 32

flagRef :: Int
flagRef = 64

-- | Flat bytecode VM opcodes (packed inside CompiledSchema.ops :: Array Int).
-- | Leaf opcodes occupy contiguous range [opStrLen .. opFalse] = [2 .. 11].
opObjExact :: Int
opObjExact = 0

opObjSimple :: Int
opObjSimple = 1

opStrLen :: Int
opStrLen = 2

opStrPat :: Int
opStrPat = 3

opStrEnum :: Int
opStrEnum = 4

opIntSimple :: Int
opIntSimple = 5

opNumSimple :: Int
opNumSimple = 6

opTypeMask :: Int
opTypeMask = 7

opConst :: Int
opConst = 8

opStrConst :: Int
opStrConst = 9

opTrue :: Int
opTrue = 10

opFalse :: Int
opFalse = 11

opArrSimple :: Int
opArrSimple = 12

opOneOfTagged :: Int
opOneOfTagged = 13

opGeneral :: Int
opGeneral = 14

opAllOf :: Int
opAllOf = 15

opAnyOf :: Int
opAnyOf = 16

opOneOf :: Int
opOneOf = 17

opNot :: Int
opNot = 18

opIfThenElse :: Int
opIfThenElse = 19

opObjReqOnly :: Int
opObjReqOnly = 20

opDepRequired :: Int
opDepRequired = 21

opDepSchema :: Int
opDepSchema = 22

opArrTuple :: Int
opArrTuple = 23

opObjMap :: Int
opObjMap = 24

opObjClosed :: Int
opObjClosed = 25

opOneOfShape :: Int
opOneOfShape = 26

opPrimConst :: Int
opPrimConst = 27

data PropTable = PropTable (Array String) (Array Int) (Array Int) Int

data PatProp = PatProp CompiledRegex String Int

data DepRule
  = DepKeys String (Array String)
  | DepSchema String Int

data MaybeCompiledRegex
  = NoRegex
  | HasRegex CompiledRegex

data ConstEnumSpec
  = NoConstEnum
  | ConstOnly JValue
  | EnumOnly (Array JValue) (Array Int)
  | ConstAndEnum JValue (Array JValue) (Array Int)

data NumSpec
  = NoNumSpec
  | NumSpec Boolean Number Boolean Number Boolean Number Boolean Number Boolean Number Int

data StrSpec
  = NoStrSpec
  | StrSpec Int Int MaybeCompiledRegex String

data ArrSpec
  = NoArrSpec
  | ArrSpec Int Int Boolean Int Boolean (Array Int) Int Int

data ObjSpec
  = NoObjSpec
  | ObjSpec Int Int PropTable Int (Array PatProp) Int (Array DepRule)

data CombSpec
  = NoCombSpec
  | CombSpec (Array Int) (Array Int) (Array Int) Int Int Int Int

data GeneralSchema = GeneralSchema
  Int
  Int
  Int
  ConstEnumSpec
  NumSpec
  StrSpec
  ArrSpec
  ObjSpec
  CombSpec

data SchemaNode
  = NObjectExact (Array String) (Array Int)
  | NObjectSimple (Array String) (Array Int) (Array Int) Int Int Int Int
  | NStringNoRegex Int Int
  | NStringPattern Int Int CompiledRegex String
  | NStringEnum Int (Array String) (Array Int)
  | NIntSimple Boolean Int Boolean Int Int
  | NNumSimple Boolean NumSpec
  | NTypeMask Int
  | NArraySimple Int Int Int Boolean
  | NOneOfTagged String Int (Array String) (Array Int)
  | NOneOfShape (Array Int)
  | NConst JValue
  | NGeneral GeneralSchema
  | NTrue
  | NFalse
  | NRef Int
  | NPending

-- | Cold constant pools as a record (UnknownType in purust -> borrowed via __vborrow alongside
-- | &ops, &strPool, &oKeys, &oVals across all hot validation loops; direct prop access in JS).
type VmPools =
  { strPool :: Array String
  , numPool :: Array Number
  , rxPool :: Array CompiledRegex
  , valPool :: Array JValue
  , genPool :: Array GeneralSchema
  }

-- | Dual-representation compiled schema wrapped in a zero-cost `newtype` over a record
-- | (erases to a flat record in PBO -> zero `Rc::unwrap_or_clone` in `purust`!).
newtype CompiledSchema = CompiledSchema
  { ops :: Array Int
  , strPool :: Array String
  , pools :: VmPools
  , rootPc :: Int
  , rootOp :: Int
  , errorNodes :: Array SchemaNode
  , errorRoot :: Int
  }

-- | Multi-schema compiled bytecode registry: all schemas linked into one contiguous
-- | `ops` bytecode image and shared `VmPools` for zero-clone batch validation.
newtype CompiledBatch = CompiledBatch
  { ops :: Array Int
  , pools :: VmPools
  , rootPcs :: Array Int
  , rootOps :: Array Int
  }

type ValidationError =
  { instancePath :: String
  , keyword :: String
  , message :: String
  }

escapeJsonPointerToken :: String -> String
escapeJsonPointerToken tok =
  let
    cps = CodePoints.toCodePointArray tok
    n = Array.length cps
    go i acc
      | i >= n = acc
      | otherwise =
          let
            cp = unsafePartial (Array.unsafeIndex cps i)
            c = fromEnum cp
          in if c == 0x7E then go (i + 1) (acc <> "~0")
             else if c == 0x2F then go (i + 1) (acc <> "~1")
             else go (i + 1) (acc <> CodePoints.singleton cp)
  in go 0 ""
