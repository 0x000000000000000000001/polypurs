module Acorn.Json
  ( astToJson
  , escapeJsonString
  ) where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Int as Int
import Data.Int.Bits ((.&.), shl, zshr)
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String.CodeUnits as SCU
import Partial.Unsafe (unsafePartial)
import Acorn.Ast
  ( AstArena
  , callFlagOptional
  , decodeBigIntDecimal
  , decodeIdent
  , decodeJsString
  , decodeTemplateCooked
  , fnFlagAsync
  , fnFlagExpression
  , fnFlagGenerator
  , litBigInt
  , litFalse
  , litNull
  , litNumber
  , litRegex
  , litString
  , litTrue
  , memberFlagComputed
  , memberFlagOptional
  , methodFlagComputed
  , methodFlagStatic
  , methodKindConstructor
  , methodKindGet
  , methodKindSet
  , nodeTypeName
  , normalizeTemplateRaw
  , parseJsNumber
  , propDefFlagComputed
  , propDefFlagStatic
  , propFlagComputed
  , propFlagMethod
  , propFlagShorthand
  , propKindGet
  , propKindSet
  , varKindConst
  , varKindLet
  )
import Acorn.Token (charCodeAt, opToString)

hexDigit :: Int -> String
hexDigit n = case n of
  0 -> "0"
  1 -> "1"
  2 -> "2"
  3 -> "3"
  4 -> "4"
  5 -> "5"
  6 -> "6"
  7 -> "7"
  8 -> "8"
  9 -> "9"
  10 -> "a"
  11 -> "b"
  12 -> "c"
  13 -> "d"
  14 -> "e"
  15 -> "f"
  _ -> "0"

escapeJsonString :: String -> String
escapeJsonString s =
  let n = SCU.length s
  in if isClean 0 n then "\"" <> s <> "\""
     else ST.run do
       out <- STArray.new
       void (STArray.push "\"" out)
       go out 0 0 n
       void (STArray.push "\"" out)
       arr <- STArray.unsafeFreeze out
       pure (Array.fold arr)
  where
  isClean i n
    | i >= n = true
    | otherwise =
        let c = charCodeAt s i
        in if c < 32 || c == 34 || c == 92 then false
           else isClean (i + 1) n
  go :: forall r. STArray.STArray r String -> Int -> Int -> Int -> ST.ST r Unit
  go out seg i n
    | i >= n =
        if seg < n then void (STArray.push (SCU.slice seg n s) out) else pure unit
    | otherwise =
        let c = charCodeAt s i
        in if c >= 32 && c /= 34 && c /= 92 then go out seg (i + 1) n
           else do
             if seg < i then void (STArray.push (SCU.slice seg i s) out) else pure unit
             let
               esc = case c of
                 34 -> "\\\""
                 92 -> "\\\\"
                 8 -> "\\b"
                 12 -> "\\f"
                 10 -> "\\n"
                 13 -> "\\r"
                 9 -> "\\t"
                 _ ->
                   "\\u00"
                     <> hexDigit ((c `zshr` 4) .&. 15)
                     <> hexDigit (c .&. 15)
             void (STArray.push esc out)
             go out (i + 1) (i + 1) n

formatJsonNumber :: Number -> String
formatJsonNumber x =
  if Number.isNaN x || not (Number.isFinite x) then "null"
  else
    let trunc = Int.floor x
    in if Int.toNumber trunc == x && x >= -2147483647.0 && x <= 2147483647.0 then
         show trunc
       else
         show x

boolJson :: Boolean -> String
boolJson b = if b then "true" else "false"

-- | Serialize an AstArena to canonical ESTree JSON matching Acorn 8.19.2 structure.
astToJson :: AstArena -> String
astToJson arena = ST.run do
  out <- STArray.new
  emitNode out arena.root
  arr <- STArray.unsafeFreeze out
  pure (Array.fold arr)
  where
  p :: forall r. STArray.STArray r String -> String -> ST.ST r Unit
  p out s = void (STArray.push s out)

  emitOpt :: forall r. STArray.STArray r String -> Int -> ST.ST r Unit
  emitOpt out nid =
    if nid < 0 then p out "null"
    else emitNode out nid

  emitList :: forall r. STArray.STArray r String -> Int -> Int -> ST.ST r Unit
  emitList out base len = do
    p out "["
    go 0
    p out "]"
    where
    go i
      | i >= len = pure unit
      | otherwise = do
          if i > 0 then p out "," else pure unit
          let cid = unsafePartial (Array.unsafeIndex arena.children (base + i))
          emitOpt out cid
          go (i + 1)

  emitNode :: forall r. STArray.STArray r String -> Int -> ST.ST r Unit
  emitNode out nid
    | nid < 0 = p out "null"
    | otherwise = do
        let
          off = nid `shl` 3
          k = unsafePartial (Array.unsafeIndex arena.nodes off)
          s = unsafePartial (Array.unsafeIndex arena.nodes (off + 1))
          e = unsafePartial (Array.unsafeIndex arena.nodes (off + 2))
          fl = unsafePartial (Array.unsafeIndex arena.nodes (off + 3))
          a = unsafePartial (Array.unsafeIndex arena.nodes (off + 4))
          b = unsafePartial (Array.unsafeIndex arena.nodes (off + 5))
          c = unsafePartial (Array.unsafeIndex arena.nodes (off + 6))
          d = unsafePartial (Array.unsafeIndex arena.nodes (off + 7))
        p out ("{\"type\":\"" <> nodeTypeName k <> "\",\"start\":" <> show s <> ",\"end\":" <> show e)
        case k of
          1 -> do -- Program
            p out ",\"body\":"
            emitList out a b
            p out (",\"sourceType\":" <> if fl /= 0 then "\"module\"" else "\"script\"")
          2 -> do -- VariableDeclaration
            p out ",\"declarations\":"
            emitList out a b
            let vk = if fl == varKindConst then "const" else if fl == varKindLet then "let" else "var"
            p out (",\"kind\":\"" <> vk <> "\"")
          3 -> do -- VariableDeclarator
            p out ",\"id\":"
            emitOpt out a
            p out ",\"init\":"
            emitOpt out b
          4 -> emitFnFields out fl a b c d -- FunctionDeclaration
          5 -> emitFnFields out fl a b c d -- FunctionExpression
          6 -> emitFnFields out fl a b c d -- ArrowFunctionExpression
          7 -> emitClassFields out a b c -- ClassDeclaration
          8 -> emitClassFields out a b c -- ClassExpression
          9 -> do -- ClassBody
            p out ",\"body\":"
            emitList out a b
          10 -> do -- MethodDefinition
            let
              mk = fl .&. 3
              mKindStr =
                if mk == methodKindConstructor then "constructor"
                else if mk == methodKindGet then "get"
                else if mk == methodKindSet then "set"
                else "method"
            p out (",\"static\":" <> boolJson ((fl .&. methodFlagStatic) /= 0))
            p out (",\"computed\":" <> boolJson ((fl .&. methodFlagComputed) /= 0))
            p out ",\"key\":"
            emitOpt out a
            p out (",\"kind\":\"" <> mKindStr <> "\"")
            p out ",\"value\":"
            emitOpt out b
          11 -> do -- PropertyDefinition
            p out (",\"static\":" <> boolJson ((fl .&. propDefFlagStatic) /= 0))
            p out (",\"computed\":" <> boolJson ((fl .&. propDefFlagComputed) /= 0))
            p out ",\"key\":"
            emitOpt out a
            p out ",\"value\":"
            emitOpt out b
          12 -> do -- StaticBlock
            p out ",\"body\":"
            emitList out a b
          13 -> do -- BlockStatement
            p out ",\"body\":"
            emitList out a b
          14 -> pure unit -- EmptyStatement
          15 -> do -- ExpressionStatement
            p out ",\"expression\":"
            emitOpt out a
          16 -> do -- IfStatement
            p out ",\"test\":"
            emitOpt out a
            p out ",\"consequent\":"
            emitOpt out b
            p out ",\"alternate\":"
            emitOpt out c
          17 -> do -- ForStatement
            p out ",\"init\":"
            emitOpt out a
            p out ",\"test\":"
            emitOpt out b
            p out ",\"update\":"
            emitOpt out c
            p out ",\"body\":"
            emitOpt out d
          18 -> do -- ForInStatement
            p out ",\"left\":"
            emitOpt out a
            p out ",\"right\":"
            emitOpt out b
            p out ",\"body\":"
            emitOpt out c
          19 -> do -- ForOfStatement
            p out (",\"await\":" <> boolJson ((fl .&. 1) /= 0))
            p out ",\"left\":"
            emitOpt out a
            p out ",\"right\":"
            emitOpt out b
            p out ",\"body\":"
            emitOpt out c
          20 -> do -- WhileStatement
            p out ",\"test\":"
            emitOpt out a
            p out ",\"body\":"
            emitOpt out b
          21 -> do -- DoWhileStatement
            p out ",\"body\":"
            emitOpt out b
            p out ",\"test\":"
            emitOpt out a
          22 -> do -- SwitchStatement
            p out ",\"discriminant\":"
            emitOpt out a
            p out ",\"cases\":"
            emitList out b c
          23 -> do -- SwitchCase
            p out ",\"consequent\":"
            emitList out b c
            p out ",\"test\":"
            emitOpt out a
          24 -> do -- TryStatement
            p out ",\"block\":"
            emitOpt out a
            p out ",\"handler\":"
            emitOpt out b
            p out ",\"finalizer\":"
            emitOpt out c
          25 -> do -- CatchClause
            p out ",\"param\":"
            emitOpt out a
            p out ",\"body\":"
            emitOpt out b
          26 -> do -- ReturnStatement
            p out ",\"argument\":"
            emitOpt out a
          27 -> do -- ThrowStatement
            p out ",\"argument\":"
            emitOpt out a
          28 -> do -- BreakStatement
            p out ",\"label\":"
            emitOpt out a
          29 -> do -- ContinueStatement
            p out ",\"label\":"
            emitOpt out a
          30 -> do -- LabeledStatement
            p out ",\"body\":"
            emitOpt out b
            p out ",\"label\":"
            emitOpt out a
          31 -> do -- WithStatement
            p out ",\"object\":"
            emitOpt out a
            p out ",\"body\":"
            emitOpt out b
          32 -> pure unit -- DebuggerStatement
          33 -> do -- ImportDeclaration
            p out ",\"specifiers\":"
            emitList out a b
            p out ",\"source\":"
            emitOpt out c
          34 -> do -- ImportSpecifier
            p out ",\"imported\":"
            emitOpt out a
            p out ",\"local\":"
            emitOpt out b
          35 -> do -- ImportDefaultSpecifier
            p out ",\"local\":"
            emitOpt out a
          36 -> do -- ImportNamespaceSpecifier
            p out ",\"local\":"
            emitOpt out a
          37 -> do -- ExportNamedDeclaration
            p out ",\"declaration\":"
            emitOpt out a
            p out ",\"specifiers\":"
            emitList out b c
            p out ",\"source\":"
            emitOpt out d
          38 -> do -- ExportSpecifier
            p out ",\"local\":"
            emitOpt out a
            p out ",\"exported\":"
            emitOpt out b
          39 -> do -- ExportDefaultDeclaration
            p out ",\"declaration\":"
            emitOpt out a
          40 -> do -- ExportAllDeclaration
            p out ",\"exported\":"
            emitOpt out a
            p out ",\"source\":"
            emitOpt out b
          41 -> do -- BinaryExpression
            p out ",\"left\":"
            emitOpt out a
            p out (",\"operator\":" <> escapeJsonString (opToString fl))
            p out ",\"right\":"
            emitOpt out b
          42 -> do -- LogicalExpression
            p out ",\"left\":"
            emitOpt out a
            p out (",\"operator\":" <> escapeJsonString (opToString fl))
            p out ",\"right\":"
            emitOpt out b
          43 -> do -- UnaryExpression
            p out (",\"operator\":" <> escapeJsonString (opToString (fl .&. 255)))
            p out (",\"prefix\":" <> boolJson ((fl .&. 256) /= 0))
            p out ",\"argument\":"
            emitOpt out a
          44 -> do -- UpdateExpression
            p out (",\"operator\":" <> escapeJsonString (opToString (fl .&. 255)))
            p out (",\"prefix\":" <> boolJson ((fl .&. 256) /= 0))
            p out ",\"argument\":"
            emitOpt out a
          45 -> do -- AssignmentExpression
            p out (",\"operator\":" <> escapeJsonString (opToString fl))
            p out ",\"left\":"
            emitOpt out a
            p out ",\"right\":"
            emitOpt out b
          46 -> do -- ConditionalExpression
            p out ",\"test\":"
            emitOpt out a
            p out ",\"consequent\":"
            emitOpt out b
            p out ",\"alternate\":"
            emitOpt out c
          47 -> do -- SequenceExpression
            p out ",\"expressions\":"
            emitList out a b
          48 -> do -- CallExpression
            p out ",\"callee\":"
            emitOpt out a
            p out ",\"arguments\":"
            emitList out b c
            p out (",\"optional\":" <> boolJson ((fl .&. callFlagOptional) /= 0))
          49 -> do -- NewExpression
            p out ",\"callee\":"
            emitOpt out a
            p out ",\"arguments\":"
            emitList out b c
          50 -> do -- MemberExpression
            p out ",\"object\":"
            emitOpt out a
            p out ",\"property\":"
            emitOpt out b
            p out (",\"computed\":" <> boolJson ((fl .&. memberFlagComputed) /= 0))
            p out (",\"optional\":" <> boolJson ((fl .&. memberFlagOptional) /= 0))
          51 -> do -- ChainExpression
            p out ",\"expression\":"
            emitOpt out a
          52 -> do -- ArrayExpression
            p out ",\"elements\":"
            emitList out a b
          53 -> do -- ObjectExpression
            p out ",\"properties\":"
            emitList out a b
          54 -> do -- Property
            let
              pk = fl .&. 3
              pKindStr =
                if pk == propKindGet then "get"
                else if pk == propKindSet then "set"
                else "init"
            p out (",\"method\":" <> boolJson ((fl .&. propFlagMethod) /= 0))
            p out (",\"shorthand\":" <> boolJson ((fl .&. propFlagShorthand) /= 0))
            p out (",\"computed\":" <> boolJson ((fl .&. propFlagComputed) /= 0))
            p out ",\"key\":"
            emitOpt out a
            p out ",\"value\":"
            emitOpt out b
            p out (",\"kind\":\"" <> pKindStr <> "\"")
          55 -> do -- SpreadElement
            p out ",\"argument\":"
            emitOpt out a
          56 -> do -- TemplateLiteral
            p out ",\"expressions\":"
            emitList out c d
            p out ",\"quasis\":"
            emitList out a b
          57 -> do -- TemplateElement
            let raw = normalizeTemplateRaw arena.src s e
            let cooked = decodeTemplateCooked arena.src s e
            p out (",\"value\":{\"raw\":" <> escapeJsonString raw <> ",\"cooked\":")
            case cooked of
              Just ck -> p out (escapeJsonString ck)
              Nothing -> p out "null"
            p out ("},\"tail\":" <> boolJson ((fl .&. 1) /= 0))
          58 -> do -- TaggedTemplateExpression
            p out ",\"tag\":"
            emitOpt out a
            p out ",\"quasi\":"
            emitOpt out b
          59 -> do -- AwaitExpression
            p out ",\"argument\":"
            emitOpt out a
          60 -> do -- YieldExpression
            p out (",\"delegate\":" <> boolJson ((fl .&. 1) /= 0))
            p out ",\"argument\":"
            emitOpt out a
          61 -> do -- Identifier
            let nm = decodeIdent arena.src s e ((fl .&. 1) /= 0)
            p out (",\"name\":" <> escapeJsonString nm)
          62 -> do -- PrivateIdentifier
            let nm = decodeIdent arena.src (s + 1) e ((fl .&. 1) /= 0)
            p out (",\"name\":" <> escapeJsonString nm)
          63 -> emitLiteralFields out s e fl a -- Literal
          64 -> pure unit -- ThisExpression
          65 -> pure unit -- Super
          66 -> do -- MetaProperty
            p out ",\"meta\":"
            emitOpt out a
            p out ",\"property\":"
            emitOpt out b
          67 -> do -- ImportExpression
            p out ",\"source\":"
            emitOpt out a
          68 -> do -- ObjectPattern
            p out ",\"properties\":"
            emitList out a b
          69 -> do -- ArrayPattern
            p out ",\"elements\":"
            emitList out a b
          70 -> do -- AssignmentPattern
            p out ",\"left\":"
            emitOpt out a
            p out ",\"right\":"
            emitOpt out b
          71 -> do -- RestElement
            p out ",\"argument\":"
            emitOpt out a
          _ -> pure unit
        p out "}"

  emitFnFields :: forall r. STArray.STArray r String -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
  emitFnFields out fl idNode pStart pLen body = do
    p out ",\"id\":"
    emitOpt out idNode
    p out (",\"expression\":" <> boolJson ((fl .&. fnFlagExpression) /= 0))
    p out (",\"generator\":" <> boolJson ((fl .&. fnFlagGenerator) /= 0))
    p out (",\"async\":" <> boolJson ((fl .&. fnFlagAsync) /= 0))
    p out ",\"params\":"
    emitList out pStart pLen
    p out ",\"body\":"
    emitOpt out body

  emitClassFields :: forall r. STArray.STArray r String -> Int -> Int -> Int -> ST.ST r Unit
  emitClassFields out idNode superNode bodyNode = do
    p out ",\"id\":"
    emitOpt out idNode
    p out ",\"superClass\":"
    emitOpt out superNode
    p out ",\"body\":"
    emitOpt out bodyNode

  emitLiteralFields :: forall r. STArray.STArray r String -> Int -> Int -> Int -> Int -> ST.ST r Unit
  emitLiteralFields out s e fl slashPos = do
    let raw = SCU.slice s e arena.src
    if fl == litNull then
      p out (",\"value\":null,\"raw\":" <> escapeJsonString raw)
    else if fl == litFalse then
      p out (",\"value\":false,\"raw\":" <> escapeJsonString raw)
    else if fl == litTrue then
      p out (",\"value\":true,\"raw\":" <> escapeJsonString raw)
    else if fl == litNumber then do
      let num = parseJsNumber arena.src s e
      p out (",\"value\":" <> formatJsonNumber num <> ",\"raw\":" <> escapeJsonString raw)
    else if fl == litString then do
      let str = decodeJsString arena.src s e
      p out (",\"value\":" <> escapeJsonString str <> ",\"raw\":" <> escapeJsonString raw)
    else if fl == litRegex then do
      let pat = SCU.slice (s + 1) slashPos arena.src
      let flags = SCU.slice (slashPos + 1) e arena.src
      p out
        ( ",\"value\":null,\"raw\":" <> escapeJsonString raw
            <> ",\"regex\":{\"pattern\":" <> escapeJsonString pat
            <> ",\"flags\":" <> escapeJsonString flags <> "}"
        )
    else if fl == litBigInt then do
      let bi = decodeBigIntDecimal arena.src s e
      p out (",\"value\":null,\"raw\":" <> escapeJsonString raw <> ",\"bigint\":" <> escapeJsonString bi)
    else
      p out (",\"value\":null,\"raw\":" <> escapeJsonString raw)
