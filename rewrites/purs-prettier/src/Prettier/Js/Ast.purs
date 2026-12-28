module Prettier.Js.Ast
  ( Span
  , zeroSpan
  , Comments
  , emptyComments
  , VarKind(..)
  , TypeExpr(..)
  , TyField
  , TyParam
  , Pattern(..)
  , ObjPatProp(..)
  , Param
  , PropKey(..)
  , ObjProp(..)
  , ArrayElem
  , ArrowBody(..)
  , Expr(..)
  , ImportSpec
  , ExportSpec
  , VarDeclarator
  , ForInit(..)
  , SwitchCase
  , ClassMember(..)
  , Stmt(..)
  , StmtNode
  , Program
  , formatJsNumber
  , normalizeProgramForEq
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Data.String.Common as SC
import Prettier.Js.Token (Comment)

type Span =
  { start :: Int
  , end :: Int
  , startLine :: Int
  , endLine :: Int
  }

zeroSpan :: Span
zeroSpan = { start: 0, end: 0, startLine: 1, endLine: 1 }

type Comments =
  { leading :: Array Comment
  , trailing :: Array Comment
  , dangling :: Array Comment
  }

emptyComments :: Comments
emptyComments = { leading: [], trailing: [], dangling: [] }

data VarKind
  = VarConst
  | VarLet
  | VarVar

derive instance eqVarKind :: Eq VarKind

type TyField =
  { name :: String
  , optional :: Boolean
  , readonly :: Boolean
  , ty :: TypeExpr
  }

type TyParam =
  { name :: String
  , optional :: Boolean
  , rest :: Boolean
  , ty :: TypeExpr
  }

data TypeExpr
  = TyName String (Array TypeExpr)
  | TyArray TypeExpr
  | TyUnion (Array TypeExpr)
  | TyIntersection (Array TypeExpr)
  | TyObject (Array TyField)
  | TyTuple (Array TypeExpr)
  | TyFunc (Array TyParam) TypeExpr
  | TyLiteral String
  | TyParen TypeExpr

derive instance eqTypeExpr :: Eq TypeExpr

data ObjPatProp
  = ObjPatKey String (Maybe Pattern) (Maybe Expr)
  | ObjPatRest String

derive instance eqObjPatProp :: Eq ObjPatProp

data Pattern
  = PatIdent String (Maybe TypeExpr)
  | PatObject (Array ObjPatProp) (Maybe TypeExpr)
  | PatArray (Array Pattern) (Maybe String) (Maybe TypeExpr)
  | PatDefault Pattern Expr

derive instance eqPattern :: Eq Pattern

type Param =
  { pattern :: Pattern
  , optional :: Boolean
  , rest :: Boolean
  , defaultVal :: Maybe Expr
  }

data PropKey
  = KeyIdent String
  | KeyString String Char
  | KeyNumber String
  | KeyComputed Expr

derive instance eqPropKey :: Eq PropKey

data ObjProp
  = PropKV
      { key :: PropKey
      , value :: Expr
      , shorthand :: Boolean
      , comments :: Comments
      }
  | PropMethod
      { async :: Boolean
      , key :: PropKey
      , typeParams :: Array String
      , params :: Array Param
      , returnType :: Maybe TypeExpr
      , body :: Array StmtNode
      , danglingComments :: Array Comment
      , comments :: Comments
      }
  | PropSpread
      { expr :: Expr
      , comments :: Comments
      }

derive instance eqObjProp :: Eq ObjProp

type ArrayElem =
  { expr :: Expr
  , comments :: Comments
  , startLine :: Int
  , blankLineBefore :: Boolean
  }

data ArrowBody
  = ArrowExpr Expr
  | ArrowBlock (Array StmtNode) (Array Comment)

derive instance eqArrowBody :: Eq ArrowBody

data Expr
  = EIdent String
  | EThis
  | ENum String
  | EStr String Char
  | EBool Boolean
  | ENull
  | ETemplate (Array String) (Array Expr)
  | EArray
      { elements :: Array ArrayElem
      , multiline :: Boolean
      , danglingComments :: Array Comment
      }
  | EObject
      { properties :: Array ObjProp
      , multiline :: Boolean
      , danglingComments :: Array Comment
      }
  | EArrow
      { async :: Boolean
      , typeParams :: Array String
      , params :: Array Param
      , returnType :: Maybe TypeExpr
      , body :: ArrowBody
      }
  | EFunc
      { async :: Boolean
      , name :: Maybe String
      , typeParams :: Array String
      , params :: Array Param
      , returnType :: Maybe TypeExpr
      , body :: Array StmtNode
      , danglingComments :: Array Comment
      }
  | EMember
      { object :: Expr
      , property :: String
      , optional :: Boolean
      }
  | EIndex
      { object :: Expr
      , index :: Expr
      , optional :: Boolean
      }
  | ECall
      { callee :: Expr
      , typeArgs :: Array TypeExpr
      , args :: Array Expr
      , optional :: Boolean
      }
  | ENew
      { callee :: Expr
      , typeArgs :: Array TypeExpr
      , args :: Array Expr
      }
  | EUnary String Expr
  | EUpdate String Boolean Expr
  | EAwait Expr
  | ESpread Expr
  | EBinary String Expr Expr
  | ELogical String Expr Expr
  | EAssign String Expr Expr
  | EConditional Expr Expr Expr
  | EAs Expr TypeExpr
  | ECommented Comments Int Expr

derive instance eqExpr :: Eq Expr

type ImportSpec =
  { imported :: String
  , local :: Maybe String
  , isType :: Boolean
  }

type ExportSpec =
  { local :: String
  , exported :: Maybe String
  }

type VarDeclarator =
  { pattern :: Pattern
  , init :: Maybe Expr
  }

data ForInit
  = ForInitVar VarKind (Array VarDeclarator)
  | ForInitExpr Expr

derive instance eqForInit :: Eq ForInit

type SwitchCase =
  { test :: Maybe Expr
  , consequent :: Array StmtNode
  }

data ClassMember
  = ClassField
      { name :: String
      , isStatic :: Boolean
      , isReadonly :: Boolean
      , optional :: Boolean
      , ty :: Maybe TypeExpr
      , init :: Maybe Expr
      , comments :: Comments
      }
  | ClassMethod
      { name :: String
      , isStatic :: Boolean
      , async :: Boolean
      , typeParams :: Array String
      , params :: Array Param
      , returnType :: Maybe TypeExpr
      , body :: Array StmtNode
      , danglingComments :: Array Comment
      , comments :: Comments
      }

derive instance eqClassMember :: Eq ClassMember

type StmtNode =
  { stmt :: Stmt
  , span :: Span
  , comments :: Comments
  , blankLineBefore :: Boolean
  }

data Stmt
  = SImport
      { isType :: Boolean
      , defaultName :: Maybe String
      , namespaceName :: Maybe String
      , named :: Array ImportSpec
      , source :: String
      }
  | SExportNamed
      { isType :: Boolean
      , specs :: Array ExportSpec
      , source :: Maybe String
      }
  | SExportDecl Stmt
  | SExportDefaultExpr Expr
  | SExportDefaultDecl Stmt
  | SVarDecl
      { kind :: VarKind
      , decls :: Array VarDeclarator
      }
  | SFuncDecl
      { async :: Boolean
      , name :: String
      , typeParams :: Array String
      , params :: Array Param
      , returnType :: Maybe TypeExpr
      , body :: Array StmtNode
      , danglingComments :: Array Comment
      }
  | SInterfaceDecl
      { name :: String
      , typeParams :: Array String
      , extends :: Array TypeExpr
      , fields :: Array TyField
      }
  | STypeAliasDecl
      { name :: String
      , typeParams :: Array String
      , ty :: TypeExpr
      }
  | SClassDecl
      { name :: String
      , typeParams :: Array String
      , superClass :: Maybe String
      , members :: Array ClassMember
      }
  | SIf
      { test :: Expr
      , consequent :: StmtNode
      , alternate :: Maybe StmtNode
      }
  | SFor
      { init :: Maybe ForInit
      , test :: Maybe Expr
      , update :: Maybe Expr
      , body :: StmtNode
      }
  | SForOf
      { kind :: VarKind
      , lhs :: Pattern
      , rhs :: Expr
      , isIn :: Boolean
      , body :: StmtNode
      }
  | SWhile
      { test :: Expr
      , body :: StmtNode
      }
  | SSwitch
      { discriminant :: Expr
      , cases :: Array SwitchCase
      , danglingComments :: Array Comment
      }
  | STry
      { block :: Array StmtNode
      , blockDangling :: Array Comment
      , catchParam :: Maybe String
      , catchBlock :: Maybe (Array StmtNode)
      , catchDangling :: Array Comment
      , finallyBlock :: Maybe (Array StmtNode)
      , finallyDangling :: Array Comment
      }
  | SReturn (Maybe Expr)
  | SThrow Expr
  | SBreak
  | SContinue
  | SBlock (Array StmtNode) (Array Comment)
  | SExpr Expr
  | SEmpty

derive instance eqStmt :: Eq Stmt

type Program =
  { body :: Array StmtNode
  , trailingComments :: Array Comment
  }

-- | Strip spans, blank-line hints, multiline flags, quote chars, and comment spans
-- | so two parsed programs can be compared for strict AST semantic equivalence
-- | (used to verify formatting preserves AST semantics across all printWidths).
normalizeProgramForEq :: Program -> Program
normalizeProgramForEq prog =
  { body: normStmtList prog.body
  , trailingComments: map normComment prog.trailingComments
  }

normStmtList :: Array StmtNode -> Array StmtNode
normStmtList nodes = map normStmtNode (Array.filter keep nodes)
  where
  keep n = case n.stmt of
    SEmpty -> Array.length n.comments.leading > 0 || Array.length n.comments.trailing > 0
    _ -> true

normComment :: Comment -> Comment
normComment c =
  { kind: c.kind
  , raw: c.raw
  , start: 0
  , end: 0
  , startLine: 0
  , endLine: 0
  , hasBlankLineBefore: false
  }

normComments :: Comments -> Comments
normComments c =
  { leading: map normComment c.leading
  , trailing: map normComment c.trailing
  , dangling: map normComment c.dangling
  }

normStmtNode :: StmtNode -> StmtNode
normStmtNode n =
  { stmt: normStmt n.stmt
  , span: zeroSpan
  , comments: normComments n.comments
  , blankLineBefore: false
  }

normStmt :: Stmt -> Stmt
normStmt s = case s of
  SImport r -> SImport r
  SExportNamed r -> SExportNamed r
  SExportDecl inner -> SExportDecl (normStmt inner)
  SExportDefaultExpr e -> SExportDefaultExpr (normExpr e)
  SExportDefaultDecl inner -> SExportDefaultDecl (normStmt inner)
  SVarDecl r -> SVarDecl (r { decls = map (\d -> { pattern: normPat d.pattern, init: map normExpr d.init }) r.decls })
  SFuncDecl r -> SFuncDecl (r { params = map normParam r.params, body = normStmtList r.body, danglingComments = map normComment r.danglingComments })
  SInterfaceDecl r -> SInterfaceDecl r
  STypeAliasDecl r -> STypeAliasDecl r
  SClassDecl r -> SClassDecl (r { members = map normClassMember r.members })
  SIf r -> SIf { test: normExpr r.test, consequent: normStmtNode r.consequent, alternate: map normStmtNode r.alternate }
  SFor r -> SFor { init: map normForInit r.init, test: map normExpr r.test, update: map normExpr r.update, body: normStmtNode r.body }
  SForOf r -> SForOf (r { lhs = normPat r.lhs, rhs = normExpr r.rhs, body = normStmtNode r.body })
  SWhile r -> SWhile { test: normExpr r.test, body: normStmtNode r.body }
  SSwitch r -> SSwitch
    { discriminant: normExpr r.discriminant
    , cases: map (\c -> { test: map normExpr c.test, consequent: normStmtList c.consequent }) r.cases
    , danglingComments: map normComment r.danglingComments
    }
  STry r -> STry
    { block: normStmtList r.block
    , blockDangling: map normComment r.blockDangling
    , catchParam: r.catchParam
    , catchBlock: map normStmtList r.catchBlock
    , catchDangling: map normComment r.catchDangling
    , finallyBlock: map normStmtList r.finallyBlock
    , finallyDangling: map normComment r.finallyDangling
    }
  SReturn e -> SReturn (map normExpr e)
  SThrow e -> SThrow (normExpr e)
  SBreak -> SBreak
  SContinue -> SContinue
  SBlock stmts dang -> SBlock (normStmtList stmts) (map normComment dang)
  SExpr e -> SExpr (normExpr e)
  SEmpty -> SEmpty

normForInit :: ForInit -> ForInit
normForInit fi = case fi of
  ForInitVar k decls -> ForInitVar k (map (\d -> { pattern: normPat d.pattern, init: map normExpr d.init }) decls)
  ForInitExpr e -> ForInitExpr (normExpr e)

normClassMember :: ClassMember -> ClassMember
normClassMember m = case m of
  ClassField r -> ClassField (r { init = map normExpr r.init, comments = normComments r.comments })
  ClassMethod r -> ClassMethod (r { params = map normParam r.params, body = normStmtList r.body, danglingComments = map normComment r.danglingComments, comments = normComments r.comments })

normParam :: Param -> Param
normParam p = p { pattern = normPat p.pattern, defaultVal = map normExpr p.defaultVal }

normPat :: Pattern -> Pattern
normPat p = case p of
  PatIdent n t -> PatIdent n t
  PatObject props t -> PatObject (map normObjPatProp props) t
  PatArray elems r t -> PatArray (map normPat elems) r t
  PatDefault inner d -> PatDefault (normPat inner) (normExpr d)

normObjPatProp :: ObjPatProp -> ObjPatProp
normObjPatProp op = case op of
  ObjPatKey k mp me -> ObjPatKey k (map normPat mp) (map normExpr me)
  ObjPatRest r -> ObjPatRest r

normPropKey :: PropKey -> PropKey
normPropKey k = case k of
  KeyString s q -> KeyString (canonicalizeStrContent s q) '"'
  KeyNumber n -> KeyNumber (formatJsNumber n)
  KeyComputed e -> KeyComputed (normExpr e)
  _ -> k

-- | Prettier 3.9.4-faithful JS/TS numeric literal normalization:
-- |   - Lowercases hex/binary/octal prefixes and hex digits (`0XFF` -> `0xff`, `0B10` -> `0b10`)
-- |   - Adds leading zero before leading dot (`.5` -> `0.5`, `.0` -> `0.0`)
-- |   - Drops redundant trailing dot (`1.` -> `1`, `1.e5` -> `1e5`)
-- |   - Trims redundant trailing fractional zeros when no numeric separator is
-- |     present in the fractional part (`1.00` -> `1.0`, `1_000.50` -> `1_000.5`,
-- |     preserving `1_000.50_0`)
-- |   - Lowercases `E` to `e`, strips `+`, strips leading exponent zeros (stopping
-- |     before `_`), and drops `e0` / `e+0` / `e-0`
formatJsNumber :: String -> String
formatJsNumber raw =
  let
    lower = SC.toLower raw
    c0 = charCodeAt lower 0
    c1 = charCodeAt lower 1
  in
    if c0 == 0x30 && (c1 == 0x78 || c1 == 0x62 || c1 == 0x6F) then
      lower
    else
      let
        len = CU.length lower
        eIdx = findChar lower 0x65 0 len
        mantissa = if eIdx < 0 then lower else CU.take eIdx lower
        expRaw = if eIdx < 0 then "" else CU.drop (eIdx + 1) lower
      in
        normalizeJsMantissa mantissa <> normalizeJsExponent expRaw

charCodeAt :: String -> Int -> Int
charCodeAt s i = case CU.charAt i s of
  Just ch -> toCharCode ch
  Nothing -> -1

findChar :: String -> Int -> Int -> Int -> Int
findChar s target i len
  | i >= len = -1
  | charCodeAt s i == target = i
  | otherwise = findChar s target (i + 1) len

normalizeJsMantissa :: String -> String
normalizeJsMantissa m =
  let
    len = CU.length m
    dotIdx = findChar m 0x2E 0 len
  in
    if dotIdx < 0 then m
    else
      let
        intPart0 = CU.take dotIdx m
        fracPart = CU.drop (dotIdx + 1) m
        intPart = if intPart0 == "" then "0" else intPart0
      in
        if fracPart == "" then intPart
        else if findChar fracPart 0x5F 0 (CU.length fracPart) >= 0 then
          intPart <> "." <> fracPart
        else
          intPart <> "." <> stripTrailingZerosKeepOne fracPart

stripTrailingZerosKeepOne :: String -> String
stripTrailingZerosKeepOne s = go (CU.length s)
  where
  go n
    | n <= 1 = CU.take n s
    | charCodeAt s (n - 1) == 0x30 = go (n - 1)
    | otherwise = CU.take n s

normalizeJsExponent :: String -> String
normalizeJsExponent raw
  | raw == "" = ""
  | otherwise =
      let
        c0 = charCodeAt raw 0
        sign = if c0 == 0x2D then "-" else ""
        digits = if c0 == 0x2D || c0 == 0x2B then CU.drop 1 raw else raw
        stripped = stripLeadingExpZeros digits
      in
        if stripped == "" || stripped == "0" then ""
        else "e" <> sign <> stripped

stripLeadingExpZeros :: String -> String
stripLeadingExpZeros s = go 0 (CU.length s)
  where
  go i len
    | i >= len = "0"
    | i + 1 < len && charCodeAt s i == 0x30 && charCodeAt s (i + 1) /= 0x5F = go (i + 1) len
    | otherwise = CU.drop i s

-- | Canonicalize string literal content by unescaping the enclosing quote
-- | (`\"` inside `"..."` or `\'` inside `'...'`) so AST semantic comparison
-- | is invariant under Prettier quote-style normalization.
canonicalizeStrContent :: String -> Char -> String
canonicalizeStrContent s origQ =
  let
    len = CU.length s
    origCode = toCharCode origQ
    origStr = CU.singleton origQ
  in
    ST.run do
      parts <- STArray.new
      let
        go i =
          if i >= len then pure unit
          else do
            let c = charCodeAt s i
            if c == 0x5C && i + 1 < len then do
              let nc = charCodeAt s (i + 1)
              if nc == origCode then do
                void $ STArray.push origStr parts
                go (i + 2)
              else do
                void $ STArray.push (CU.slice i (i + 2) s) parts
                go (i + 2)
            else do
              void $ STArray.push (CU.slice i (i + 1) s) parts
              go (i + 1)
      go 0
      frozen <- STArray.unsafeFreeze parts
      pure (SC.joinWith "" frozen)

normArrayElem :: ArrayElem -> ArrayElem
normArrayElem el =
  { expr: normExpr el.expr
  , comments: normComments el.comments
  , startLine: 0
  , blankLineBefore: false
  }

normObjProp :: ObjProp -> ObjProp
normObjProp p = case p of
  PropKV r -> PropKV { key: normPropKey r.key, value: normExpr r.value, shorthand: r.shorthand, comments: normComments r.comments }
  PropMethod r -> PropMethod (r { key = normPropKey r.key, params = map normParam r.params, body = normStmtList r.body, danglingComments = map normComment r.danglingComments, comments = normComments r.comments })
  PropSpread r -> PropSpread { expr: normExpr r.expr, comments: normComments r.comments }

normArrowBody :: ArrowBody -> ArrowBody
normArrowBody b = case b of
  ArrowExpr e -> ArrowExpr (normExpr e)
  ArrowBlock stmts dang -> ArrowBlock (normStmtList stmts) (map normComment dang)

normExpr :: Expr -> Expr
normExpr e = case e of
  ENum n -> ENum (formatJsNumber n)
  EStr s q -> EStr (canonicalizeStrContent s q) '"'
  ETemplate qs es -> ETemplate qs (map normExpr es)
  EArray r -> EArray { elements: map normArrayElem r.elements, multiline: false, danglingComments: map normComment r.danglingComments }
  EObject r -> EObject { properties: map normObjProp r.properties, multiline: false, danglingComments: map normComment r.danglingComments }
  EArrow r -> EArrow (r { params = map normParam r.params, body = normArrowBody r.body })
  EFunc r -> EFunc (r { params = map normParam r.params, body = normStmtList r.body, danglingComments = map normComment r.danglingComments })
  EMember r -> EMember (r { object = normExpr r.object })
  EIndex r -> EIndex (r { object = normExpr r.object, index = normExpr r.index })
  ECall r -> ECall (r { callee = normExpr r.callee, args = map normExpr r.args })
  ENew r -> ENew (r { callee = normExpr r.callee, args = map normExpr r.args })
  EUnary op x -> EUnary op (normExpr x)
  EUpdate op pre x -> EUpdate op pre (normExpr x)
  EAwait x -> EAwait (normExpr x)
  ESpread x -> ESpread (normExpr x)
  EBinary op l r -> EBinary op (normExpr l) (normExpr r)
  ELogical op l r -> normLogicalAssoc op (normExpr l) (normExpr r)
  EAssign op l r -> EAssign op (normExpr l) (normExpr r)
  EConditional c t f -> EConditional (normExpr c) (normExpr t) (normExpr f)
  EAs x ty -> EAs (normExpr x) ty
  ECommented c _ inner ->
    let nc = normComments c
    in if Array.length nc.leading == 0 && Array.length nc.trailing == 0 && Array.length nc.dangling == 0 then
         normExpr inner
       else
         ECommented nc 0 (normExpr inner)
  _ -> e

-- | Normalize same-operator logical chains left-associatively since `&&`, `||`,
-- | and `??` are strictly associative in JS/TS and flattened by Prettier.
-- | Iterative `ST` loop avoids recursive call depth and avoids triggering gopurs's
-- | duplicate `__rslab_h_0 :=` codegen bug in auto-parallelized `map` bodies.
normLogicalAssoc :: String -> Expr -> Expr -> Expr
normLogicalAssoc op l r = case r of
  ELogical opR _ _ | opR == op -> ST.run do
    accRef <- STRef.new l
    curRef <- STRef.new r
    doneRef <- STRef.new false
    ST.while (map not (STRef.read doneRef)) do
      cur <- STRef.read curRef
      case cur of
        ELogical opC rl rr | opC == op -> do
          acc <- STRef.read accRef
          _ <- STRef.write (ELogical op acc rl) accRef
          _ <- STRef.write rr curRef
          pure unit
        other -> do
          acc <- STRef.read accRef
          _ <- STRef.write (ELogical op acc other) accRef
          _ <- STRef.write true doneRef
          pure unit
    STRef.read accRef
  _ -> ELogical op l r
