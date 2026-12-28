module Jq.Bytecode
  ( PathSeg(..)
  , Builtin0(..)
  , Builtin1(..)
  , CtrlInstr(..)
  , Instr(..)
  , Program
  , binOpToTag
  , builtin0ToTag
  , builtin1ToTag
  ) where

import Prelude

import Data.Maybe (Maybe)
import Data.Tuple (Tuple)
import Jq.Ast (BinOp(..))
import Jq.Json (JValue)

data PathSeg
  = PathKey String
  | PathIdx Number
  | PathSlice (Maybe Number) (Maybe Number)

derive instance eqPathSeg :: Eq PathSeg

-- | Zero-argument native builtins (operate directly on TOS without array boxing).
data Builtin0
  = B0Keys
  | B0KeysUnsorted
  | B0Length
  | B0Utf8ByteLength
  | B0Type
  | B0Add
  | B0Flatten
  | B0Reverse
  | B0Sort
  | B0Unique
  | B0Min
  | B0Max
  | B0ToEntries
  | B0FromEntries
  | B0AsciiDowncase
  | B0AsciiUpcase
  | B0ToNumber
  | B0ToString
  | B0ToBoolean
  | B0FromJson
  | B0ToJson
  | B0Floor
  | B0Ceil
  | B0Round
  | B0Trunc
  | B0Abs
  | B0FAbs
  | B0Sqrt
  | B0Not
  | B0Explode
  | B0Implode
  | B0Transpose
  | B0Infinite
  | B0Nan
  | B0IsInfinite
  | B0IsNan
  | B0IsFinite
  | B0IsNormal
  | B0Format String
  -- Array-keyed helper builtins used by sort_by / group_by / unique_by / min_by / max_by
  | B0SortByPairs
  | B0GroupByPairs
  | B0UniqueByPairs
  | B0MinByPairs
  | B0MaxByPairs

derive instance eqBuiltin0 :: Eq Builtin0

-- | One-argument native builtins (receive arg0 and input directly without array boxing).
data Builtin1
  = B1Has
  | B1FlattenN
  | B1DelPaths
  | B1Split
  | B1Join
  | B1StartsWith
  | B1EndsWith
  | B1LTrimStr
  | B1RTrimStr
  | B1Contains
  | B1Inside
  | B1Indices
  | B1Index
  | B1RIndex
  | B1BSearch

derive instance eqBuiltin1 :: Eq Builtin1

-- | Control-flow, path, range, slice, def, update, and multi-arg opcodes.
data CtrlInstr
  = CtrlSlice Boolean Boolean
  | CtrlToStringInterp
  | CtrlStrConcat
  | CtrlCollectStart Int
  | CtrlDefFunc Int Int (Array (Tuple Int (Maybe Int)))
  | CtrlAltStart Int Int
  | CtrlAltCheck Int
  | CtrlReduceStart Int Int
  | CtrlReducePrep Int
  | CtrlReduceStore Int
  | CtrlForeachStart Int
  | CtrlForeachPrep Int
  | CtrlForeachStore Int
  | CtrlTryBegin Int
  | CtrlTryEnd
  | CtrlLabelBegin Int Int
  | CtrlLabelEnd
  | CtrlBreak Int
  | CtrlRange1
  | CtrlRange2
  | CtrlRange3
  | CtrlPathStart
  | CtrlPathEmit
  | CtrlAssignApply
  | CtrlLimitStart Boolean Int
  | CtrlLimitCheck Int
  | CtrlGetPath
  | CtrlSetPath
  | CtrlError0
  | CtrlError1
  | CtrlSelectType Int
  | CtrlBranchContainer Int Int
  | CtrlRecurse0
  | CtrlUpdateField String Int
  | CtrlUpdateFieldDone
  | CtrlMapValues Int
  | CtrlMapValuesDone
  | CtrlUpdateStart Int
  | CtrlUpdateDone

-- | Symbolic VM bytecode instructions emitted by the compiler before flat lowering.
data Instr
  = OpField String
  | OpLoadConst JValue
  | OpPushConst JValue
  | OpDup
  | OpPop
  | OpSwap
  | OpOver
  | OpJump Int
  | OpJumpIfFalse Int
  | OpJumpIfTrue Int
  | OpBinOp BinOp
  | OpEach
  | OpIndex
  | OpLoadVar Int String
  | OpBindVar Int
  | OpPushScope
  | OpPopScope
  | OpCall Int String (Array Int)
  | OpRet
  | OpBuiltin0 Builtin0
  | OpBuiltin1 Builtin1
  | OpFork Int
  | OpBacktrack
  | OpEmit
  | OpCollectPush
  | OpObjNew
  | OpObjSet
  | OpUnaryNeg
  | OpCtrl CtrlInstr

-- | Flat unboxed bytecode program for zero-clone instruction fetch and jump-table dispatch.
type Program =
  { ops :: Array Int
  , args :: Array Int
  , args2 :: Array Int
  , strPool :: Array String
  , valPool :: Array JValue
  , extraPool :: Array Instr
  , entryPc :: Int
  }

binOpToTag :: BinOp -> Int
binOpToTag = case _ of
  OpEq -> 0
  OpNe -> 1
  OpLt -> 2
  OpLe -> 3
  OpGt -> 4
  OpGe -> 5
  OpAdd -> 6
  OpSub -> 7
  OpMul -> 8
  OpDiv -> 9
  OpMod -> 10
  OpAnd -> 11
  OpOr -> 12
  OpAlt -> 13

-- | Returns >= 0 for taggable Builtin0 opcodes, or -1 for B0Format String.
builtin0ToTag :: Builtin0 -> Int
builtin0ToTag = case _ of
  B0Keys -> 0
  B0KeysUnsorted -> 1
  B0Length -> 2
  B0Utf8ByteLength -> 3
  B0Type -> 4
  B0Add -> 5
  B0Flatten -> 6
  B0Reverse -> 7
  B0Sort -> 8
  B0Unique -> 9
  B0Min -> 10
  B0Max -> 11
  B0ToEntries -> 12
  B0FromEntries -> 13
  B0AsciiDowncase -> 14
  B0AsciiUpcase -> 15
  B0ToNumber -> 16
  B0ToString -> 17
  B0ToBoolean -> 18
  B0FromJson -> 19
  B0ToJson -> 20
  B0Floor -> 21
  B0Ceil -> 22
  B0Round -> 23
  B0Trunc -> 24
  B0Abs -> 25
  B0FAbs -> 26
  B0Sqrt -> 27
  B0Not -> 28
  B0Explode -> 29
  B0Implode -> 30
  B0Transpose -> 31
  B0Infinite -> 32
  B0Nan -> 33
  B0IsInfinite -> 34
  B0IsNan -> 35
  B0IsFinite -> 36
  B0IsNormal -> 37
  B0SortByPairs -> 38
  B0GroupByPairs -> 39
  B0UniqueByPairs -> 40
  B0MinByPairs -> 41
  B0MaxByPairs -> 42
  B0Format _ -> -1

builtin1ToTag :: Builtin1 -> Int
builtin1ToTag = case _ of
  B1Has -> 0
  B1FlattenN -> 1
  B1DelPaths -> 2
  B1Split -> 3
  B1Join -> 4
  B1StartsWith -> 5
  B1EndsWith -> 6
  B1LTrimStr -> 7
  B1RTrimStr -> 8
  B1Contains -> 9
  B1Inside -> 10
  B1Indices -> 11
  B1Index -> 12
  B1RIndex -> 13
  B1BSearch -> 14
