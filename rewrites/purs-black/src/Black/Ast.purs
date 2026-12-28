module Black.Ast
  ( Module(..)
  , StmtItem
  , CommentLine
  , Stmt(..)
  , Decorator
  , Param(..)
  , ParamItem
  , Arg(..)
  , ArgItem
  , ExprItem
  , DictEntry(..)
  , DictItem
  , Alias
  , AliasItem
  , WithItem
  , WithItemWrap
  , ExceptHandler
  , ElifBranch
  , CompClause
  , SlicePart(..)
  , Expr(..)
  , BinOp(..)
  , UnaryOp(..)
  , BoolOp(..)
  , CmpOp(..)
  , isSimpleAtomForPower
  , isSimpleSlicePart
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple)

type CommentLine =
  { text :: String
  , blanks :: Int
  }

type StmtItem =
  { stmt :: Stmt
  , blanks :: Int
  , inlineComment :: Maybe String
  }

newtype Module = Module
  { stmts :: Array StmtItem
  }

type Decorator =
  { expr :: Expr
  , blanks :: Int
  , inlineComment :: Maybe String
  , leadingComments :: Array CommentLine
  }

data Param
  = ParamRegular
      { name :: String
      , ann :: Maybe Expr
      , defaultVal :: Maybe Expr
      }
  | ParamStarArg
      { name :: String
      , ann :: Maybe Expr
      }
  | ParamKwArg
      { name :: String
      , ann :: Maybe Expr
      }
  | ParamStarOnly
  | ParamPosOnly

type ParamItem =
  { leadingComments :: Array CommentLine
  , param :: Param
  , inlineComment :: Maybe String
  }

data Arg
  = ArgPos Expr
  | ArgKw { name :: String, value :: Expr }
  | ArgStar Expr
  | ArgKwStar Expr

type ArgItem =
  { leadingComments :: Array CommentLine
  , arg :: Arg
  , inlineComment :: Maybe String
  }

type ExprItem =
  { leadingComments :: Array CommentLine
  , expr :: Expr
  , inlineComment :: Maybe String
  }

data DictEntry
  = DictKV Expr Expr
  | DictUnpack Expr

type DictItem =
  { leadingComments :: Array CommentLine
  , entry :: DictEntry
  , inlineComment :: Maybe String
  }

type Alias =
  { name :: String
  , asName :: Maybe String
  }

type AliasItem =
  { leadingComments :: Array CommentLine
  , alias :: Alias
  , inlineComment :: Maybe String
  }

type WithItem =
  { ctxExpr :: Expr
  , optionalVar :: Maybe Expr
  }

type WithItemWrap =
  { leadingComments :: Array CommentLine
  , item :: WithItem
  , inlineComment :: Maybe String
  }

type ExceptHandler =
  { leadingComments :: Array CommentLine
  , isStar :: Boolean
  , typ :: Maybe Expr
  , name :: Maybe String
  , inlineComment :: Maybe String
  , body :: Array StmtItem
  , blanks :: Int
  }

type ElifBranch =
  { leadingComments :: Array CommentLine
  , test :: Expr
  , inlineComment :: Maybe String
  , body :: Array StmtItem
  , blanks :: Int
  }

type CompClause =
  { isAsync :: Boolean
  , target :: Expr
  , iter :: Expr
  , ifs :: Array Expr
  }

data SlicePart
  = SliceIndex Expr
  | SliceRange (Maybe Expr) (Maybe Expr) (Maybe Expr)

data UnaryOp
  = UPos
  | UNeg
  | UInvert
  | UNot

derive instance eqUnaryOp :: Eq UnaryOp

data BoolOp
  = OpAnd
  | OpOr

derive instance eqBoolOp :: Eq BoolOp

data BinOp
  = OpAdd
  | OpSub
  | OpMul
  | OpMatMul
  | OpDiv
  | OpFloorDiv
  | OpMod
  | OpPow
  | OpLShift
  | OpRShift
  | OpBitOr
  | OpBitXor
  | OpBitAnd

derive instance eqBinOp :: Eq BinOp

data CmpOp
  = CmpEq
  | CmpNeq
  | CmpLt
  | CmpLe
  | CmpGt
  | CmpGe
  | CmpIs
  | CmpIsNot
  | CmpIn
  | CmpNotIn

derive instance eqCmpOp :: Eq CmpOp

data Stmt
  = SComment String
  | SExpr Expr
  | SAssign
      { targets :: Array Expr
      , value :: Expr
      }
  | SAnnAssign
      { target :: Expr
      , ann :: Expr
      , value :: Maybe Expr
      }
  | SAugAssign
      { target :: Expr
      , op :: String
      , value :: Expr
      }
  | SReturn (Maybe Expr)
  | SYield (Maybe Expr)
  | SYieldFrom Expr
  | SRaise (Maybe Expr) (Maybe Expr)
  | SAssert Expr (Maybe Expr)
  | SPass
  | SBreak
  | SContinue
  | SDel (Array Expr)
  | SGlobal (Array String)
  | SNonlocal (Array String)
  | SImport (Array Alias)
  | SFromImport
      { level :: Int
      , moduleName :: Maybe String
      , names :: Array AliasItem
      , isStar :: Boolean
      , hasParens :: Boolean
      , hasTrailingComma :: Boolean
      , trailingComments :: Array CommentLine
      }
  | SFuncDef
      { isAsync :: Boolean
      , decorators :: Array Decorator
      , name :: String
      , params :: Array ParamItem
      , hasTrailingComma :: Boolean
      , trailingComments :: Array CommentLine
      , returnAnn :: Maybe Expr
      , body :: Array StmtItem
      }
  | SClassDef
      { decorators :: Array Decorator
      , name :: String
      , bases :: Array ArgItem
      , hasParens :: Boolean
      , hasTrailingComma :: Boolean
      , trailingComments :: Array CommentLine
      , body :: Array StmtItem
      }
  | SIf
      { test :: Expr
      , body :: Array StmtItem
      , elifs :: Array ElifBranch
      , elseLeadingComments :: Array CommentLine
      , elseInlineComment :: Maybe String
      , elseBody :: Maybe (Array StmtItem)
      , elseBlanks :: Int
      }
  | SFor
      { isAsync :: Boolean
      , target :: Expr
      , iter :: Expr
      , body :: Array StmtItem
      , elseLeadingComments :: Array CommentLine
      , elseInlineComment :: Maybe String
      , elseBody :: Maybe (Array StmtItem)
      , elseBlanks :: Int
      }
  | SWhile
      { test :: Expr
      , body :: Array StmtItem
      , elseLeadingComments :: Array CommentLine
      , elseInlineComment :: Maybe String
      , elseBody :: Maybe (Array StmtItem)
      , elseBlanks :: Int
      }
  | SWith
      { isAsync :: Boolean
      , items :: Array WithItemWrap
      , hasParens :: Boolean
      , hasTrailingComma :: Boolean
      , trailingComments :: Array CommentLine
      , body :: Array StmtItem
      }
  | STry
      { body :: Array StmtItem
      , handlers :: Array ExceptHandler
      , elseLeadingComments :: Array CommentLine
      , elseInlineComment :: Maybe String
      , elseBody :: Maybe (Array StmtItem)
      , elseBlanks :: Int
      , finallyLeadingComments :: Array CommentLine
      , finallyInlineComment :: Maybe String
      , finallyBody :: Maybe (Array StmtItem)
      , finallyBlanks :: Int
      }

data Expr
  = EName String
  | ENumber String
  | EStrings (Array String)
  | EBool Boolean
  | ENone
  | EEllipsis
  | EUnary UnaryOp Expr
  | EBinOp BinOp Expr Expr
  | EBoolOp BoolOp (Array Expr)
  | ECompare Expr (Array (Tuple CmpOp Expr))
  | ETernary
      { body :: Expr
      , test :: Expr
      , orelse :: Expr
      }
  | ELambda
      { params :: Array Param
      , body :: Expr
      }
  | ENamedExpr
      { target :: String
      , value :: Expr
      }
  | EAwait Expr
  | EYield (Maybe Expr)
  | EYieldFrom Expr
  | EStarred Expr
  | EAttr Expr String
  | ESubscript
      { value :: Expr
      , slices :: Array SlicePart
      , hasTrailingComma :: Boolean
      }
  | ECall
      { func :: Expr
      , args :: Array ArgItem
      , hasTrailingComma :: Boolean
      , trailingComments :: Array CommentLine
      }
  | EList
      { items :: Array ExprItem
      , hasTrailingComma :: Boolean
      , trailingComments :: Array CommentLine
      }
  | ESet
      { items :: Array ExprItem
      , hasTrailingComma :: Boolean
      , trailingComments :: Array CommentLine
      }
  | ETuple
      { items :: Array ExprItem
      , hasParens :: Boolean
      , hasTrailingComma :: Boolean
      , trailingComments :: Array CommentLine
      }
  | EDict
      { items :: Array DictItem
      , hasTrailingComma :: Boolean
      , trailingComments :: Array CommentLine
      }
  | EListComp
      { elt :: Expr
      , clauses :: Array CompClause
      }
  | ESetComp
      { elt :: Expr
      , clauses :: Array CompClause
      }
  | EGenExp
      { elt :: Expr
      , clauses :: Array CompClause
      , hasParens :: Boolean
      }
  | EDictComp
      { key :: Expr
      , val :: Expr
      , clauses :: Array CompClause
      }
  | EParen
      { expr :: Expr
      , leadingComments :: Array CommentLine
      , inlineComment :: Maybe String
      , trailingComments :: Array CommentLine
      }

-- | Black 25.11.0 rule for '**' spacing:
-- | No spaces around '**' when operand is simple: NAME, NUMBER, dotted attribute chain on NAME,
-- | or unary op on simple operand (e.g. 2**3, a.b**2, 2**-3, 2**3**4).
isSimpleAtomForPower :: Expr -> Boolean
isSimpleAtomForPower = case _ of
  EName _ -> true
  ENumber _ -> true
  EBool _ -> true
  ENone -> true
  EAttr base _ -> isSimpleAtomForPower base
  EUnary UPos e -> isSimpleAtomForPower e
  EUnary UNeg e -> isSimpleAtomForPower e
  EUnary UInvert e -> isSimpleAtomForPower e
  EBinOp OpPow l r -> isSimpleAtomForPower l && isSimpleAtomForPower r
  _ -> false

-- | Black 25.11.0 rule for slice ':' spacing:
-- | Simple slice operand is NAME, NUMBER, STRING (single), or unary +/-/~ on NAME/NUMBER.
-- | Anything else (a.b, a+1, f(), a[0], ...) triggers spaces around all ':' in the slice.
isSimpleSlicePart :: Maybe Expr -> Boolean
isSimpleSlicePart = case _ of
  Nothing -> true
  Just e -> isSimpleSliceExpr e

isSimpleSliceExpr :: Expr -> Boolean
isSimpleSliceExpr = case _ of
  EName _ -> true
  ENumber _ -> true
  EStrings ss -> Array.length ss == 1
  EBool _ -> true
  ENone -> true
  EUnary UPos e -> isSimpleSliceAtom e
  EUnary UNeg e -> isSimpleSliceAtom e
  EUnary UInvert e -> isSimpleSliceAtom e
  _ -> false

isSimpleSliceAtom :: Expr -> Boolean
isSimpleSliceAtom = case _ of
  EName _ -> true
  ENumber _ -> true
  _ -> false
