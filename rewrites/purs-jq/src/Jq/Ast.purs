module Jq.Ast
  ( BinOp(..)
  , AssignOp(..)
  , ObjPatEntry(..)
  , Pattern(..)
  , ObjEntry(..)
  , StrPart(..)
  , FuncParam(..)
  , FuncDef
  , Expr(..)
  ) where

import Prelude

import Data.Maybe (Maybe)
import Data.Tuple (Tuple)
import Jq.Json (JValue)

data BinOp
  = OpAdd
  | OpSub
  | OpMul
  | OpDiv
  | OpMod
  | OpEq
  | OpNe
  | OpLt
  | OpLe
  | OpGt
  | OpGe
  | OpAnd
  | OpOr
  | OpAlt

derive instance eqBinOp :: Eq BinOp

data AssignOp
  = AsgEq     -- =
  | AsgPipe   -- |=
  | AsgAdd    -- +=
  | AsgSub    -- -=
  | AsgMul    -- *=
  | AsgDiv    -- /=
  | AsgMod    -- %=
  | AsgAlt    -- //=

derive instance eqAssignOp :: Eq AssignOp

data ObjPatEntry
  = PatKeyLit String Pattern
  | PatKeyVar String (Maybe Pattern) -- {$a} or {$a: pat}
  | PatKeyExpr Expr Pattern          -- {($k): pat}

data Pattern
  = PatVar String
  | PatArr (Array Pattern)
  | PatObj (Array ObjPatEntry)
  | PatAlt Pattern Pattern           -- pat1 ?// pat2

data ObjEntry
  = ObjKeyLit String Expr
  | ObjKeyExpr Expr Expr
  | ObjShorthandKey String           -- {a} -> {"a": .a}
  | ObjShorthandVar String           -- {$x} -> {"x": $x}
  | ObjShorthandExpr Expr            -- {"\(k)"} -> evaluate k once, set {k: .[k]}

data StrPart
  = StrLit String
  | StrInterp Expr

data FuncParam
  = ParamFilter String
  | ParamValue String

type FuncDef =
  { name :: String
  , params :: Array FuncParam
  , body :: Expr
  }

data Expr
  = EIdentity
  | ERecurse
  | ELit JValue
  | EVar String
  | EField String
  | EIndex Boolean Expr Expr
  | ESlice Boolean Expr (Maybe Expr) (Maybe Expr)
  | EEach
  | EOpt Expr
  | EPipe Expr Expr
  | EComma Expr Expr
  | EBinOp BinOp Expr Expr
  | EUnaryNeg Expr
  | EArr (Maybe Expr)
  | EObj (Array ObjEntry)
  | EIf Expr Expr (Array (Tuple Expr Expr)) (Maybe Expr)
  | ETry Expr (Maybe Expr)
  | EAs Expr Pattern Expr
  | EReduce Expr Pattern Expr Expr
  | EForeach Expr Pattern Expr Expr (Maybe Expr)
  | EDef FuncDef Expr
  | ECall String (Array Expr)
  | EBuiltin String (Array Expr)     -- Hygienic internal builtin call (ignores local user defs)
  | EAssign AssignOp Expr Expr
  | EStrInterp (Array StrPart)
  | ELabel String Expr
  | EBreak String
  | EFormat String
