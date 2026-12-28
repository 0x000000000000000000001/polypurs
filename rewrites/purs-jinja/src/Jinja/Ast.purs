module Jinja.Ast
  ( Literal(..)
  , UnaryOp(..)
  , BinOp(..)
  , Expr(..)
  , Node(..)
  , MacroDef
  , Template
  , CompiledTemplate
  , CompiledEnv
  ) where

import Prelude

import Data.Map (Map)
import Data.Maybe (Maybe)
import Data.Tuple (Tuple)

data Literal
  = LNull
  | LBool Boolean
  | LInt Int
  | LFloat Number
  | LString String

derive instance eqLiteral :: Eq Literal

data UnaryOp
  = UNeg
  | UPos
  | UNot

derive instance eqUnaryOp :: Eq UnaryOp

data BinOp
  = BAdd
  | BSub
  | BMul
  | BDiv
  | BFloorDiv
  | BMod
  | BPow
  | BConcat
  | BEq
  | BNe
  | BLt
  | BLe
  | BGt
  | BGe
  | BAnd
  | BOr
  | BIn
  | BNotIn

derive instance eqBinOp :: Eq BinOp

data Expr
  = ELit Literal
  | EVar String
  | EList (Array Expr)
  | EDict (Array (Tuple Expr Expr))
  | EAttr Expr String
  | ESubscript Expr Expr
  | ESlice Expr (Maybe Expr) (Maybe Expr) (Maybe Expr)
  | EUnary UnaryOp Expr
  | EBin BinOp Expr Expr
  | ETernary Expr Expr (Maybe Expr)
  | EFilter Expr String (Array Expr) (Array (Tuple String Expr))
  | ETest Expr String Boolean (Array Expr) (Array (Tuple String Expr))
  | ECall Expr (Array Expr) (Array (Tuple String Expr))

type MacroDef =
  { name :: String
  , params :: Array (Tuple String (Maybe Expr))
  , body :: Array Node
  }

data Node
  = NText String
  | NOutput Expr
  | NIf (Array (Tuple Expr (Array Node))) (Array Node)
  | NFor (Array String) Expr (Maybe Expr) (Array Node) (Array Node)
  | NSet (Array String) Expr
  | NSetBlock String (Array Node)
  | NBlock String (Array Node)
  | NExtends String
  | NInclude String Boolean
  | NMacro MacroDef
  | NCall Expr (Array String) (Array Node)

type Template =
  { name :: String
  , nodes :: Array Node
  , extends :: Maybe String
  , blocks :: Map String (Array Node)
  , macros :: Array MacroDef
  }

type CompiledTemplate =
  { name :: String
  , preamble :: Array Node
  , rootNodes :: Array Node
  , blockChains :: Map String (Array (Array Node))
  , macros :: Array MacroDef
  }

type CompiledEnv =
  { autoescape :: Boolean
  , templates :: Map String CompiledTemplate
  }
