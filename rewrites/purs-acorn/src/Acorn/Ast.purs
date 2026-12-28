module Acorn.Ast where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Enum (toEnum)
import Data.Int as Int
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodePoints as SCP
import Data.String.CodeUnits as SCU
import Partial.Unsafe (unsafePartial)
import Acorn.Token (charCodeAt, codeUnitToString, hexVal, isHexDigit)

-- Flat Interleaved ESTree AST Arena (stride 8 ints per node for L1 cache locality).
-- Node layout at base = nid * 8:
--   +0: kind
--   +1: start (UTF-16 code unit offset)
--   +2: end   (UTF-16 code unit offset)
--   +3: flags
--   +4: slot A
--   +5: slot B
--   +6: slot C
--   +7: slot D
type AstArena =
  { src :: String
  , root :: Int
  , nodeCount :: Int
  , nodes :: Array Int
  , children :: Array Int
  }

type ParseError =
  { pos :: Int
  , message :: String
  }

type SourceOptions =
  { isModule :: Boolean
  }

-- ESTree node kind constants

nkProgram :: Int
nkProgram = 1

nkVariableDeclaration :: Int
nkVariableDeclaration = 2

nkVariableDeclarator :: Int
nkVariableDeclarator = 3

nkFunctionDeclaration :: Int
nkFunctionDeclaration = 4

nkFunctionExpression :: Int
nkFunctionExpression = 5

nkArrowFunctionExpression :: Int
nkArrowFunctionExpression = 6

nkClassDeclaration :: Int
nkClassDeclaration = 7

nkClassExpression :: Int
nkClassExpression = 8

nkClassBody :: Int
nkClassBody = 9

nkMethodDefinition :: Int
nkMethodDefinition = 10

nkPropertyDefinition :: Int
nkPropertyDefinition = 11

nkStaticBlock :: Int
nkStaticBlock = 12

nkBlockStatement :: Int
nkBlockStatement = 13

nkEmptyStatement :: Int
nkEmptyStatement = 14

nkExpressionStatement :: Int
nkExpressionStatement = 15

nkIfStatement :: Int
nkIfStatement = 16

nkForStatement :: Int
nkForStatement = 17

nkForInStatement :: Int
nkForInStatement = 18

nkForOfStatement :: Int
nkForOfStatement = 19

nkWhileStatement :: Int
nkWhileStatement = 20

nkDoWhileStatement :: Int
nkDoWhileStatement = 21

nkSwitchStatement :: Int
nkSwitchStatement = 22

nkSwitchCase :: Int
nkSwitchCase = 23

nkTryStatement :: Int
nkTryStatement = 24

nkCatchClause :: Int
nkCatchClause = 25

nkReturnStatement :: Int
nkReturnStatement = 26

nkThrowStatement :: Int
nkThrowStatement = 27

nkBreakStatement :: Int
nkBreakStatement = 28

nkContinueStatement :: Int
nkContinueStatement = 29

nkLabeledStatement :: Int
nkLabeledStatement = 30

nkWithStatement :: Int
nkWithStatement = 31

nkDebuggerStatement :: Int
nkDebuggerStatement = 32

nkImportDeclaration :: Int
nkImportDeclaration = 33

nkImportSpecifier :: Int
nkImportSpecifier = 34

nkImportDefaultSpecifier :: Int
nkImportDefaultSpecifier = 35

nkImportNamespaceSpecifier :: Int
nkImportNamespaceSpecifier = 36

nkExportNamedDeclaration :: Int
nkExportNamedDeclaration = 37

nkExportSpecifier :: Int
nkExportSpecifier = 38

nkExportDefaultDeclaration :: Int
nkExportDefaultDeclaration = 39

nkExportAllDeclaration :: Int
nkExportAllDeclaration = 40

nkBinaryExpression :: Int
nkBinaryExpression = 41

nkLogicalExpression :: Int
nkLogicalExpression = 42

nkUnaryExpression :: Int
nkUnaryExpression = 43

nkUpdateExpression :: Int
nkUpdateExpression = 44

nkAssignmentExpression :: Int
nkAssignmentExpression = 45

nkConditionalExpression :: Int
nkConditionalExpression = 46

nkSequenceExpression :: Int
nkSequenceExpression = 47

nkCallExpression :: Int
nkCallExpression = 48

nkNewExpression :: Int
nkNewExpression = 49

nkMemberExpression :: Int
nkMemberExpression = 50

nkChainExpression :: Int
nkChainExpression = 51

nkArrayExpression :: Int
nkArrayExpression = 52

nkObjectExpression :: Int
nkObjectExpression = 53

nkProperty :: Int
nkProperty = 54

nkSpreadElement :: Int
nkSpreadElement = 55

nkTemplateLiteral :: Int
nkTemplateLiteral = 56

nkTemplateElement :: Int
nkTemplateElement = 57

nkTaggedTemplateExpression :: Int
nkTaggedTemplateExpression = 58

nkAwaitExpression :: Int
nkAwaitExpression = 59

nkYieldExpression :: Int
nkYieldExpression = 60

nkIdentifier :: Int
nkIdentifier = 61

nkPrivateIdentifier :: Int
nkPrivateIdentifier = 62

nkLiteral :: Int
nkLiteral = 63

nkThisExpression :: Int
nkThisExpression = 64

nkSuper :: Int
nkSuper = 65

nkMetaProperty :: Int
nkMetaProperty = 66

nkImportExpression :: Int
nkImportExpression = 67

nkObjectPattern :: Int
nkObjectPattern = 68

nkArrayPattern :: Int
nkArrayPattern = 69

nkAssignmentPattern :: Int
nkAssignmentPattern = 70

nkRestElement :: Int
nkRestElement = 71

-- Flag constants

varKindVar :: Int
varKindVar = 0

varKindLet :: Int
varKindLet = 1

varKindConst :: Int
varKindConst = 2

fnFlagAsync :: Int
fnFlagAsync = 1

fnFlagGenerator :: Int
fnFlagGenerator = 2

fnFlagExpression :: Int
fnFlagExpression = 4

methodKindMethod :: Int
methodKindMethod = 0

methodKindConstructor :: Int
methodKindConstructor = 1

methodKindGet :: Int
methodKindGet = 2

methodKindSet :: Int
methodKindSet = 3

methodFlagStatic :: Int
methodFlagStatic = 4

methodFlagComputed :: Int
methodFlagComputed = 8

propDefFlagStatic :: Int
propDefFlagStatic = 1

propDefFlagComputed :: Int
propDefFlagComputed = 2

propKindInit :: Int
propKindInit = 0

propKindGet :: Int
propKindGet = 1

propKindSet :: Int
propKindSet = 2

propFlagMethod :: Int
propFlagMethod = 4

propFlagShorthand :: Int
propFlagShorthand = 8

propFlagComputed :: Int
propFlagComputed = 16

memberFlagComputed :: Int
memberFlagComputed = 1

memberFlagOptional :: Int
memberFlagOptional = 2

callFlagOptional :: Int
callFlagOptional = 1

litNull :: Int
litNull = 0

litFalse :: Int
litFalse = 1

litTrue :: Int
litTrue = 2

litNumber :: Int
litNumber = 3

litString :: Int
litString = 4

litRegex :: Int
litRegex = 5

litBigInt :: Int
litBigInt = 6

nodeTypeName :: Int -> String
nodeTypeName k = case k of
  1 -> "Program"
  2 -> "VariableDeclaration"
  3 -> "VariableDeclarator"
  4 -> "FunctionDeclaration"
  5 -> "FunctionExpression"
  6 -> "ArrowFunctionExpression"
  7 -> "ClassDeclaration"
  8 -> "ClassExpression"
  9 -> "ClassBody"
  10 -> "MethodDefinition"
  11 -> "PropertyDefinition"
  12 -> "StaticBlock"
  13 -> "BlockStatement"
  14 -> "EmptyStatement"
  15 -> "ExpressionStatement"
  16 -> "IfStatement"
  17 -> "ForStatement"
  18 -> "ForInStatement"
  19 -> "ForOfStatement"
  20 -> "WhileStatement"
  21 -> "DoWhileStatement"
  22 -> "SwitchStatement"
  23 -> "SwitchCase"
  24 -> "TryStatement"
  25 -> "CatchClause"
  26 -> "ReturnStatement"
  27 -> "ThrowStatement"
  28 -> "BreakStatement"
  29 -> "ContinueStatement"
  30 -> "LabeledStatement"
  31 -> "WithStatement"
  32 -> "DebuggerStatement"
  33 -> "ImportDeclaration"
  34 -> "ImportSpecifier"
  35 -> "ImportDefaultSpecifier"
  36 -> "ImportNamespaceSpecifier"
  37 -> "ExportNamedDeclaration"
  38 -> "ExportSpecifier"
  39 -> "ExportDefaultDeclaration"
  40 -> "ExportAllDeclaration"
  41 -> "BinaryExpression"
  42 -> "LogicalExpression"
  43 -> "UnaryExpression"
  44 -> "UpdateExpression"
  45 -> "AssignmentExpression"
  46 -> "ConditionalExpression"
  47 -> "SequenceExpression"
  48 -> "CallExpression"
  49 -> "NewExpression"
  50 -> "MemberExpression"
  51 -> "ChainExpression"
  52 -> "ArrayExpression"
  53 -> "ObjectExpression"
  54 -> "Property"
  55 -> "SpreadElement"
  56 -> "TemplateLiteral"
  57 -> "TemplateElement"
  58 -> "TaggedTemplateExpression"
  59 -> "AwaitExpression"
  60 -> "YieldExpression"
  61 -> "Identifier"
  62 -> "PrivateIdentifier"
  63 -> "Literal"
  64 -> "ThisExpression"
  65 -> "Super"
  66 -> "MetaProperty"
  67 -> "ImportExpression"
  68 -> "ObjectPattern"
  69 -> "ArrayPattern"
  70 -> "AssignmentPattern"
  71 -> "RestElement"
  _ -> "Unknown"

-- Value decoding helpers (pure, zero-FFI, cross-backend UTF-8/UTF-16 safe)

appendCodePoint :: forall r. Int -> STArray.STArray r String -> ST.ST r Unit
appendCodePoint cp out =
  if cp <= 0xFFFF then
    void (STArray.push (codeUnitToString cp) out)
  else
    case toEnum cp of
      Just cpVal -> void (STArray.push (SCP.singleton cpVal) out)
      Nothing -> pure unit

decodeIdent :: String -> Int -> Int -> Boolean -> String
decodeIdent src start end hasEsc =
  if not hasEsc then
    SCU.slice start end src
  else
    ST.run do
      out <- STArray.new
      go out start
      arr <- STArray.unsafeFreeze out
      pure (Array.fold arr)
  where
  go :: forall r. STArray.STArray r String -> Int -> ST.ST r Unit
  go out i
    | i >= end = pure unit
    | otherwise =
        let c = charCodeAt src i
        in if c == 92 && i + 1 < end && charCodeAt src (i + 1) == 117 then
             if i + 2 < end && charCodeAt src (i + 2) == 123 then
               let res = readBracedHex src (i + 3) end 0
               in do
                 appendCodePoint res.val out
                 go out res.next
             else
               let
                 cp =
                   (hexVal (charCodeAt src (i + 2)) `shl` 12)
                     .|. (hexVal (charCodeAt src (i + 3)) `shl` 8)
                     .|. (hexVal (charCodeAt src (i + 4)) `shl` 4)
                     .|. hexVal (charCodeAt src (i + 5))
               in do
                 appendCodePoint cp out
                 go out (i + 6)
           else do
             void (STArray.push (SCU.slice i (i + 1) src) out)
             go out (i + 1)

readBracedHex :: String -> Int -> Int -> Int -> { val :: Int, next :: Int }
readBracedHex src i end acc
  | i >= end = { val: acc, next: i }
  | otherwise =
      let c = charCodeAt src i
      in if c == 125 then { val: acc, next: i + 1 }
         else readBracedHex src (i + 1) end (acc * 16 + hexVal c)

hasBackslash :: String -> Int -> Int -> Boolean
hasBackslash src i end
  | i >= end = false
  | charCodeAt src i == 92 = true
  | otherwise = hasBackslash src (i + 1) end

hasBackslashOrCr :: String -> Int -> Int -> Boolean
hasBackslashOrCr src i end
  | i >= end = false
  | otherwise =
      let c = charCodeAt src i
      in if c == 92 || c == 13 then true
         else hasBackslashOrCr src (i + 1) end

decodeJsString :: String -> Int -> Int -> String
decodeJsString src start end =
  let
    s0 = start + 1
    e0 = end - 1
  in
    if not (hasBackslash src s0 e0) then
      SCU.slice s0 e0 src
    else
      ST.run do
        out <- STArray.new
        go out s0 s0
        arr <- STArray.unsafeFreeze out
        pure (Array.fold arr)
  where
  go :: forall r. STArray.STArray r String -> Int -> Int -> ST.ST r Unit
  go out segStart i
    | i >= end - 1 =
        if segStart < end - 1 then void (STArray.push (SCU.slice segStart (end - 1) src) out)
        else pure unit
    | charCodeAt src i /= 92 = go out segStart (i + 1)
    | otherwise = do
        if segStart < i then void (STArray.push (SCU.slice segStart i src) out) else pure unit
        if i + 1 >= end - 1 then pure unit
        else
          let nc = charCodeAt src (i + 1)
          in case nc of
            110 -> do
              void (STArray.push "\n" out)
              go out (i + 2) (i + 2)
            114 -> do
              void (STArray.push "\r" out)
              go out (i + 2) (i + 2)
            116 -> do
              void (STArray.push "\t" out)
              go out (i + 2) (i + 2)
            98 -> do
              void (STArray.push (codeUnitToString 8) out)
              go out (i + 2) (i + 2)
            102 -> do
              void (STArray.push (codeUnitToString 12) out)
              go out (i + 2) (i + 2)
            118 -> do
              void (STArray.push (codeUnitToString 11) out)
              go out (i + 2) (i + 2)
            10 -> go out (i + 2) (i + 2)
            13 ->
              let nxt = if i + 2 < end - 1 && charCodeAt src (i + 2) == 10 then i + 3 else i + 2
              in go out nxt nxt
            0x2028 -> go out (i + 2) (i + 2)
            0x2029 -> go out (i + 2) (i + 2)
            120 ->
              if i + 3 < end - 1 then
                let v = (hexVal (charCodeAt src (i + 2)) `shl` 4) .|. hexVal (charCodeAt src (i + 3))
                in do
                  void (STArray.push (codeUnitToString v) out)
                  go out (i + 4) (i + 4)
              else go out (i + 2) (i + 2)
            117 ->
              if i + 2 < end - 1 && charCodeAt src (i + 2) == 123 then
                let res = readBracedHex src (i + 3) (end - 1) 0
                in do
                  appendCodePoint res.val out
                  go out res.next res.next
              else if i + 5 < end - 1 then
                let
                  v =
                    (hexVal (charCodeAt src (i + 2)) `shl` 12)
                      .|. (hexVal (charCodeAt src (i + 3)) `shl` 8)
                      .|. (hexVal (charCodeAt src (i + 4)) `shl` 4)
                      .|. hexVal (charCodeAt src (i + 5))
                in do
                  void (STArray.push (codeUnitToString v) out)
                  go out (i + 6) (i + 6)
              else go out (i + 2) (i + 2)
            48 -> do
              void (STArray.push (codeUnitToString 0) out)
              go out (i + 2) (i + 2)
            _ -> do
              void (STArray.push (SCU.slice (i + 1) (i + 2) src) out)
              go out (i + 2) (i + 2)

normalizeTemplateRaw :: String -> Int -> Int -> String
normalizeTemplateRaw src start end =
  if not (hasCr start) then SCU.slice start end src
  else ST.run do
    out <- STArray.new
    go out start start
    arr <- STArray.unsafeFreeze out
    pure (Array.fold arr)
  where
  hasCr i
    | i >= end = false
    | charCodeAt src i == 13 = true
    | otherwise = hasCr (i + 1)
  go :: forall r. STArray.STArray r String -> Int -> Int -> ST.ST r Unit
  go out seg i
    | i >= end =
        if seg < end then void (STArray.push (SCU.slice seg end src) out)
        else pure unit
    | charCodeAt src i /= 13 = go out seg (i + 1)
    | otherwise = do
        if seg < i then void (STArray.push (SCU.slice seg i src) out) else pure unit
        void (STArray.push "\n" out)
        let nxt = if i + 1 < end && charCodeAt src (i + 1) == 10 then i + 2 else i + 1
        go out nxt nxt

decodeTemplateCooked :: String -> Int -> Int -> Maybe String
decodeTemplateCooked src start end =
  if not (hasBackslashOrCr src start end) then
    Just (SCU.slice start end src)
  else
    ST.run do
      out <- STArray.new
      ok <- go out start start
      if ok then do
        arr <- STArray.unsafeFreeze out
        pure (Just (Array.fold arr))
      else pure Nothing
  where
  go :: forall r. STArray.STArray r String -> Int -> Int -> ST.ST r Boolean
  go out seg i
    | i >= end = do
        if seg < end then void (STArray.push (SCU.slice seg end src) out) else pure unit
        pure true
    | otherwise =
        let c = charCodeAt src i
        in if c == 13 then do
             if seg < i then void (STArray.push (SCU.slice seg i src) out) else pure unit
             void (STArray.push "\n" out)
             let nxt = if i + 1 < end && charCodeAt src (i + 1) == 10 then i + 2 else i + 1
             go out nxt nxt
           else if c /= 92 then
             go out seg (i + 1)
           else do
             if seg < i then void (STArray.push (SCU.slice seg i src) out) else pure unit
             if i + 1 >= end then pure false
             else
               let nc = charCodeAt src (i + 1)
               in case nc of
                 110 -> do
                   void (STArray.push "\n" out)
                   go out (i + 2) (i + 2)
                 114 -> do
                   void (STArray.push "\r" out)
                   go out (i + 2) (i + 2)
                 116 -> do
                   void (STArray.push "\t" out)
                   go out (i + 2) (i + 2)
                 98 -> do
                   void (STArray.push (codeUnitToString 8) out)
                   go out (i + 2) (i + 2)
                 102 -> do
                   void (STArray.push (codeUnitToString 12) out)
                   go out (i + 2) (i + 2)
                 118 -> do
                   void (STArray.push (codeUnitToString 11) out)
                   go out (i + 2) (i + 2)
                 10 -> go out (i + 2) (i + 2)
                 13 ->
                   let nxt = if i + 2 < end && charCodeAt src (i + 2) == 10 then i + 3 else i + 2
                   in go out nxt nxt
                 0x2028 -> go out (i + 2) (i + 2)
                 0x2029 -> go out (i + 2) (i + 2)
                 120 ->
                   if i + 3 < end
                     && isHexDigit (charCodeAt src (i + 2))
                     && isHexDigit (charCodeAt src (i + 3))
                   then
                     let v = (hexVal (charCodeAt src (i + 2)) `shl` 4) .|. hexVal (charCodeAt src (i + 3))
                     in do
                       void (STArray.push (codeUnitToString v) out)
                       go out (i + 4) (i + 4)
                   else pure false
                 117 ->
                   if i + 2 < end && charCodeAt src (i + 2) == 123 then
                     let res = validateBracedHex src (i + 3) end 0 0
                     in if res.ok then do
                          appendCodePoint res.val out
                          go out res.next res.next
                        else pure false
                   else if i + 5 < end
                     && isHexDigit (charCodeAt src (i + 2))
                     && isHexDigit (charCodeAt src (i + 3))
                     && isHexDigit (charCodeAt src (i + 4))
                     && isHexDigit (charCodeAt src (i + 5))
                   then
                     let
                       v =
                         (hexVal (charCodeAt src (i + 2)) `shl` 12)
                           .|. (hexVal (charCodeAt src (i + 3)) `shl` 8)
                           .|. (hexVal (charCodeAt src (i + 4)) `shl` 4)
                           .|. hexVal (charCodeAt src (i + 5))
                     in do
                       void (STArray.push (codeUnitToString v) out)
                       go out (i + 6) (i + 6)
                   else pure false
                 48 ->
                   if i + 2 < end && charCodeAt src (i + 2) >= 48 && charCodeAt src (i + 2) <= 57 then
                     pure false
                   else do
                     void (STArray.push (codeUnitToString 0) out)
                     go out (i + 2) (i + 2)
                 _ ->
                   if nc >= 49 && nc <= 57 then pure false
                   else do
                     void (STArray.push (SCU.slice (i + 1) (i + 2) src) out)
                     go out (i + 2) (i + 2)

validateBracedHex :: String -> Int -> Int -> Int -> Int -> { ok :: Boolean, val :: Int, next :: Int }
validateBracedHex src i end acc count
  | i >= end = { ok: false, val: 0, next: i }
  | otherwise =
      let c = charCodeAt src i
      in if c == 125 then { ok: count > 0 && acc <= 0x10FFFF, val: acc, next: i + 1 }
         else if isHexDigit c then
           let acc' = acc * 16 + hexVal c
           in if acc' > 0x10FFFF then { ok: false, val: 0, next: i }
              else validateBracedHex src (i + 1) end acc' (count + 1)
         else { ok: false, val: 0, next: i }

stripUnderscores :: String -> Int -> Int -> String
stripUnderscores src start end =
  if not (hasUnder start) then SCU.slice start end src
  else ST.run do
    out <- STArray.new
    go out start start
    arr <- STArray.unsafeFreeze out
    pure (Array.fold arr)
  where
  hasUnder i
    | i >= end = false
    | charCodeAt src i == 95 = true
    | otherwise = hasUnder (i + 1)
  go :: forall r. STArray.STArray r String -> Int -> Int -> ST.ST r Unit
  go out seg i
    | i >= end = if seg < end then void (STArray.push (SCU.slice seg end src) out) else pure unit
    | charCodeAt src i /= 95 = go out seg (i + 1)
    | otherwise = do
        if seg < i then void (STArray.push (SCU.slice seg i src) out) else pure unit
        go out (i + 1) (i + 1)

parseRadixNumber :: String -> Int -> Int -> Number -> Number
parseRadixNumber src start end base = go start 0.0
  where
  go i acc
    | i >= end = acc
    | otherwise =
        let c = charCodeAt src i
        in if c == 95 then go (i + 1) acc
           else go (i + 1) (acc * base + Int.toNumber (hexVal c))

parseJsNumber :: String -> Int -> Int -> Number
parseJsNumber src start end =
  let c0 = charCodeAt src start
  in if c0 == 48 && start + 1 < end then
       let c1 = charCodeAt src (start + 1)
       in if c1 == 120 || c1 == 88 then parseRadixNumber src (start + 2) end 16.0
          else if c1 == 98 || c1 == 66 then parseRadixNumber src (start + 2) end 2.0
          else if c1 == 111 || c1 == 79 then parseRadixNumber src (start + 2) end 8.0
          else fromMaybe 0.0 (Number.fromString (stripUnderscores src start end))
     else
       fromMaybe 0.0 (Number.fromString (stripUnderscores src start end))

decodeBigIntDecimal :: String -> Int -> Int -> String
decodeBigIntDecimal src start end =
  let
    bodyEnd = end - 1
    c0 = charCodeAt src start
  in
    if c0 == 48 && start + 1 < bodyEnd then
      let c1 = charCodeAt src (start + 1)
      in if c1 == 120 || c1 == 88 then radixToDecimal src (start + 2) bodyEnd 16
         else if c1 == 98 || c1 == 66 then radixToDecimal src (start + 2) bodyEnd 2
         else if c1 == 111 || c1 == 79 then radixToDecimal src (start + 2) bodyEnd 8
         else trimLeadingZeros (stripUnderscores src start bodyEnd)
    else
      trimLeadingZeros (stripUnderscores src start bodyEnd)

trimLeadingZeros :: String -> String
trimLeadingZeros s =
  let n = SCU.length s
  in go 0 n
  where
  go i n
    | i >= n - 1 = SCU.slice i n s
    | charCodeAt s i == 48 = go (i + 1) n
    | otherwise = SCU.slice i n s

radixToDecimal :: String -> Int -> Int -> Int -> String
radixToDecimal src start end base = ST.run do
  digits <- STArray.new
  void (STArray.push 0 digits)
  lenRef <- STRef.new 1
  let
    step i
      | i >= end = pure unit
      | otherwise =
          let c = charCodeAt src i
          in if c == 95 then step (i + 1)
             else do
               let d = hexVal c
               len <- STRef.read lenRef
               carryRef <- STRef.new d
               ST.for 0 len \k -> do
                 cur <- unsafePartial (STArrayP.peek k digits)
                 carry <- STRef.read carryRef
                 let prod = cur * base + carry
                 void (unsafePartial (STArrayP.poke k (prod `mod` 10) digits))
                 void (STRef.write (prod / 10) carryRef)
               ST.while
                 ( do
                     carry <- STRef.read carryRef
                     pure (carry > 0)
                 )
                 ( do
                     carry <- STRef.read carryRef
                     void (STArray.push (carry `mod` 10) digits)
                     void (STRef.modify (_ + 1) lenRef)
                     void (STRef.write (carry / 10) carryRef)
                 )
               step (i + 1)
  step start
  len <- STRef.read lenRef
  out <- STArray.new
  let
    emit k
      | k < 0 = pure unit
      | otherwise = do
          dig <- unsafePartial (STArrayP.peek k digits)
          void (STArray.push (codeUnitToString (48 + dig)) out)
          emit (k - 1)
  emit (len - 1)
  arr <- STArray.unsafeFreeze out
  pure (Array.fold arr)

-- | Walk the entire AST arena and compute exact node count and deterministic
-- | 31-bit structural + span digest using an explicit iterative stack
-- | with 100% local non-escaping STArray/STRef state (zero closures, zero heap refs).
type AstDigest =
  { nodes :: Int
  , digest :: Int
  }

-- Child-traversal shape per ESTree node kind (1..71):
--   0: leaf
--   1: a
--   2: a, b
--   3: a, b, c
--   4: a, b, c, d
--   5: list(a, b)
--   6: a, list(b, c)
--   7: a, list(b, c), d
--   8: list(a, b), c
--   9: list(a, b), list(c, d)
-- Bit-packed 4-bit child-shape table (8 shapes per 32-bit Int, zero CAF/TLS overhead).
nodeChildShape :: Int -> Int
nodeChildShape k =
  if k >= 0 && k <= 71 then
    let
      w = case k `zshr` 3 of
        0 -> 930555216
        1 -> 274014803
        2 -> 1713517379
        3 -> 571543843
        4 -> 309400192
        5 -> 1394676258
        6 -> 307565158
        7 -> 70153
        _ -> 307565056
    in
      (w `zshr` ((k .&. 7) `shl` 2)) .&. 15
  else 0

-- Exact remainder mod 33554393 (= 2^25 - 39) for all 0 <= v <= 2^31 - 1, zero division.
modDigest :: Int -> Int
modDigest v =
  let r = (v .&. 33554431) + ((v `zshr` 25) * 39)
  in if r >= 33554393 then r - 33554393 else r

-- Cold helper for rare node shapes (3, 4, 7, 8, 9: < 5% of AST nodes), keeping
-- the hot walkDigestLoop tiny and register-clean for shapes 0, 1, 2, 5, 6 (95%).
pushStackVal :: forall r. STArray r Int -> STArray r Int -> Int -> ST.ST r Unit
pushStackVal meta stack v = do
  pt <- unsafePartial (STArrayP.peek 0 meta)
  pc <- unsafePartial (STArrayP.peek 1 meta)
  if pt < pc then
    void (unsafePartial (STArrayP.poke pt v stack))
  else do
    _ <- STArray.push v stack
    void (unsafePartial (STArrayP.poke 1 (pc + 1) meta))
  void (unsafePartial (STArrayP.poke 0 (pt + 1) meta))

pushStackList :: forall r. Array Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
pushStackList children meta stack start cnt =
  if cnt > 0 then do
    iRef <- STRef.new (cnt - 1)
    ST.while
      ( do
          ii <- STRef.read iRef
          pure (ii >= 0)
      )
      ( do
          ii <- STRef.read iRef
          _ <- STRef.write (ii - 1) iRef
          let cid = unsafePartial (Array.unsafeIndex children (start + ii))
          pushStackVal meta stack (if cid >= 0 then cid else (-2))
      )
  else pure unit

pushRareChildren :: forall r. Array Int -> Array Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Int
pushRareChildren nodes children meta stack off shape = do
  let
    a = unsafePartial (Array.unsafeIndex nodes (off + 4))
    b = unsafePartial (Array.unsafeIndex nodes (off + 5))
    c = unsafePartial (Array.unsafeIndex nodes (off + 6))
    d = unsafePartial (Array.unsafeIndex nodes (off + 7))
  if shape == 3 then do
    if c >= 0 then pushStackVal meta stack c else pure unit
    if b >= 0 then pushStackVal meta stack b else pure unit
    pure (if a >= 0 then a else (-1))
  else if shape == 7 then do
    if d >= 0 then pushStackVal meta stack d else pure unit
    pushStackList children meta stack b c
    pure (if a >= 0 then a else (-1))
  else if shape == 4 then do
    if d >= 0 then pushStackVal meta stack d else pure unit
    if c >= 0 then pushStackVal meta stack c else pure unit
    if b >= 0 then pushStackVal meta stack b else pure unit
    pure (if a >= 0 then a else (-1))
  else if shape == 8 then do
    if c >= 0 then pushStackVal meta stack c else pure unit
    pushStackList children meta stack a b
    pure (-1)
  else if shape == 9 then do
    pushStackList children meta stack c d
    pushStackList children meta stack a b
    pure (-1)
  else pure (-1)

walkDigestLoop :: forall r. Array Int -> Array Int -> STArray r Int -> STArray r Int -> Int -> ST.ST r AstDigest
walkDigestLoop nodes children meta stack root = do
  countRef <- STRef.new 0
  hashRef <- STRef.new 17
  curRef <- STRef.new root
  idxRef <- STRef.new 0
  topRef <- STRef.new 0
  capRef <- STRef.new 256
  ST.while
    ( do
        c <- STRef.read curRef
        t <- STRef.read topRef
        pure (c /= (-1) || t > 0)
    )
    ( do
        c0 <- STRef.read curRef
        item <-
          if c0 == (-1) then do
            t <- STRef.read topRef
            let t1 = t - 1
            _ <- STRef.write t1 topRef
            unsafePartial (STArrayP.peek t1 stack)
          else
            pure c0
        if item == (-2) then do
          h <- STRef.read hashRef
          _ <- STRef.write (modDigest ((h * 31) + 7)) hashRef
          void (STRef.write (-1) curRef)
        else if item >= 0 then do
          let
            off = item `shl` 3
            k = unsafePartial (Array.unsafeIndex nodes off)
            s = unsafePartial (Array.unsafeIndex nodes (off + 1))
            e = unsafePartial (Array.unsafeIndex nodes (off + 2))
          cnt <- STRef.read countRef
          _ <- STRef.write (cnt + 1) countRef
          h0 <- STRef.read hashRef
          let v1 = (h0 * 31) + k
          let r1 = (v1 .&. 33554431) + ((v1 `zshr` 25) * 39)
          let v2 = (r1 * 31) + s
          let r2 = (v2 .&. 33554431) + ((v2 `zshr` 25) * 39)
          let v3 = (r2 * 31) + e
          let r3 = (v3 .&. 33554431) + ((v3 `zshr` 25) * 39)
          let h3 = if r3 >= 33554393 then r3 - 33554393 else r3
          _ <- STRef.write h3 hashRef
          if k >= 61 && k <= 65 then
            void (STRef.write (-1) curRef)
          else do
            let shape = nodeChildShape k
            if shape == 0 then
              void (STRef.write (-1) curRef)
            else if shape == 1 then do
              let a = unsafePartial (Array.unsafeIndex nodes (off + 4))
              void (STRef.write (if a >= 0 then a else (-1)) curRef)
            else if shape == 2 then do
              let a = unsafePartial (Array.unsafeIndex nodes (off + 4))
              let b = unsafePartial (Array.unsafeIndex nodes (off + 5))
              if a >= 0 then do
                if b >= 0 then do
                  t <- STRef.read topRef
                  cap <- STRef.read capRef
                  if t < cap then do
                    _ <- unsafePartial (STArrayP.poke t b stack)
                    void (STRef.write (t + 1) topRef)
                  else do
                    _ <- unsafePartial (STArrayP.poke 0 t meta)
                    _ <- unsafePartial (STArrayP.poke 1 cap meta)
                    pushStackVal meta stack b
                    _ <- STRef.write (t + 1) topRef
                    void (STRef.write (cap + 1) capRef)
                else pure unit
                void (STRef.write a curRef)
              else
                void (STRef.write (if b >= 0 then b else (-1)) curRef)
            else if shape == 5 || shape == 6 then do
              let a = unsafePartial (Array.unsafeIndex nodes (off + 4))
              let b = unsafePartial (Array.unsafeIndex nodes (off + 5))
              let
                lStart = if shape == 5 then a else b
                lLen = if shape == 5 then b else unsafePartial (Array.unsafeIndex nodes (off + 6))
                stopIdx = if shape == 5 then 1 else 0
              if lLen > stopIdx then do
                _ <- STRef.write (lLen - 1) idxRef
                ST.while
                  ( do
                      ii <- STRef.read idxRef
                      pure (ii >= stopIdx)
                  )
                  ( do
                      ii <- STRef.read idxRef
                      _ <- STRef.write (ii - 1) idxRef
                      let cid = unsafePartial (Array.unsafeIndex children (lStart + ii))
                      let pushV = if cid >= 0 then cid else (-2)
                      t <- STRef.read topRef
                      cap <- STRef.read capRef
                      if t < cap then do
                        _ <- unsafePartial (STArrayP.poke t pushV stack)
                        void (STRef.write (t + 1) topRef)
                      else do
                        _ <- unsafePartial (STArrayP.poke 0 t meta)
                        _ <- unsafePartial (STArrayP.poke 1 cap meta)
                        pushStackVal meta stack pushV
                        _ <- STRef.write (t + 1) topRef
                        void (STRef.write (cap + 1) capRef)
                  )
              else pure unit
              if shape == 5 then
                if lLen > 0 then do
                  let first = unsafePartial (Array.unsafeIndex children lStart)
                  void (STRef.write (if first >= 0 then first else (-2)) curRef)
                else
                  void (STRef.write (-1) curRef)
              else
                void (STRef.write (if a >= 0 then a else (-1)) curRef)
            else do
              t0 <- STRef.read topRef
              cap0 <- STRef.read capRef
              _ <- unsafePartial (STArrayP.poke 0 t0 meta)
              _ <- unsafePartial (STArrayP.poke 1 cap0 meta)
              nxt <- pushRareChildren nodes children meta stack off shape
              t1 <- unsafePartial (STArrayP.peek 0 meta)
              cap1 <- unsafePartial (STArrayP.peek 1 meta)
              _ <- STRef.write t1 topRef
              _ <- STRef.write cap1 capRef
              void (STRef.write nxt curRef)
        else
          void (STRef.write (-1) curRef)
    )
  nodesCount <- STRef.read countRef
  digest <- STRef.read hashRef
  pure { nodes: nodesCount, digest }

computeAstDigest :: AstArena -> AstDigest
computeAstDigest arena = ST.run do
  meta <- STArray.new
  _ <- STArray.push 0 meta
  _ <- STArray.push 256 meta
  stack <- STArray.thaw (Array.replicate 256 0)
  walkDigestLoop arena.nodes arena.children meta stack arena.root
