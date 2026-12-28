module Prettier.Js.Printer
  ( programToDoc
  , formatJs
  , formatJsWith
  ) where

import Prelude hiding (join)

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Data.String.Pattern as StrPat
import Data.Tuple (Tuple(..))
import Prettier.Doc (Doc, PrintOptions, align, concat, conditionalGroup, defaultOptions, empty, fill, group, groupWith, hardline, ifBreak, indent, join, line, lineSuffix, printDocToString, softline, text)
import Prettier.Js.Ast
  ( ArrayElem
  , ArrowBody(..)
  , ClassMember(..)
  , Comments
  , ExportSpec
  , Expr(..)
  , ForInit(..)
  , ImportSpec
  , ObjPatProp(..)
  , ObjProp(..)
  , Param
  , Pattern(..)
  , Program
  , PropKey(..)
  , Stmt(..)
  , StmtNode
  , SwitchCase
  , TyField
  , TyParam
  , TypeExpr(..)
  , VarDeclarator
  , VarKind(..)
  , formatJsNumber
  )
import Prettier.Js.Parser (parseJs)
import Prettier.Js.Token (Comment, CommentKind(..))

-- | Format JS/TS source using default Prettier options (`printWidth: 80`).
formatJs :: String -> Either String String
formatJs = formatJsWith defaultOptions

-- | Format JS/TS source using explicit `PrintOptions`.
formatJsWith :: PrintOptions -> String -> Either String String
formatJsWith opts src = map (\prog -> printDocToString opts (programToDoc prog)) (parseJs src)

-- | Convert a parsed JS/TS `Program` into a Prettier-faithful `Doc`.
programToDoc :: Program -> Doc
programToDoc prog =
  let
    keptBody = Array.filter keepStmtNode prog.body
    hasStmts = Array.length keptBody > 0
    hasTrailing = Array.length prog.trailingComments > 0
  in
    if not hasStmts && not hasTrailing then empty
    else
      let
        bodyDoc = printStmtNodes keptBody
        trailDoc =
          if hasTrailing then
            concat
              [ if hasStmts then
                  case Array.index prog.trailingComments 0 of
                    Just c0 | c0.hasBlankLineBefore -> concat [ hardline, hardline ]
                    _ -> hardline
                else empty
              , printStandaloneComments prog.trailingComments
              ]
          else empty
      in
        concat [ bodyDoc, trailDoc, hardline ]

printStandaloneComments :: Array Comment -> Doc
printStandaloneComments comments =
  let
    n = Array.length comments
  in
    if n == 0 then empty
    else concat $ ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        case Array.index comments i of
          Just c -> do
            when (i > 0) do
              void $ STArray.push hardline out
              when c.hasBlankLineBefore do
                void $ STArray.push hardline out
            void $ STArray.push (text c.raw) out
          Nothing -> pure unit
      STArray.unsafeFreeze out

printLeadingComments :: Array Comment -> Doc
printLeadingComments comments = printLeadingCommentsForLine (-1) comments

printLeadingCommentsForLine :: Int -> Array Comment -> Doc
printLeadingCommentsForLine targetLine comments =
  let
    n = Array.length comments
  in
    if n == 0 then empty
    else concat $ ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        case Array.index comments i of
          Just c -> do
            when (i > 0) do
              when c.hasBlankLineBefore do
                void $ STArray.push hardline out
            void $ STArray.push (text c.raw) out
            if c.kind == BlockComment && targetLine > 0 && c.endLine == targetLine then
              void $ STArray.push (text " ") out
            else
              void $ STArray.push hardline out
          Nothing -> pure unit
      STArray.unsafeFreeze out

printTrailingComments :: Array Comment -> Doc
printTrailingComments comments =
  if Array.length comments == 0 then empty
  else concat (map printOne comments)
  where
  printOne :: Comment -> Doc
  printOne c = case c.kind of
    LineComment -> lineSuffix (concat [ text " ", text c.raw ])
    BlockComment -> concat [ text " ", text c.raw ]

printTrailingAfterCommaComments :: Array Comment -> Doc
printTrailingAfterCommaComments comments =
  if Array.length comments == 0 then empty
  else concat (map printOne comments)
  where
  printOne :: Comment -> Doc
  printOne c = lineSuffix (concat [ text " ", text c.raw ])

printStmtNodes :: Array StmtNode -> Doc
printStmtNodes rawNodes =
  let
    nodes = Array.filter keepStmtNode rawNodes
    n = Array.length nodes
  in
    if n == 0 then empty
    else concat $ ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        case Array.index nodes i of
          Just node -> do
            when (i > 0) do
              void $ STArray.push hardline out
              when node.blankLineBefore do
                void $ STArray.push hardline out
            void $ STArray.push (printStmtNode node) out
          Nothing -> pure unit
      STArray.unsafeFreeze out

keepStmtNode :: StmtNode -> Boolean
keepStmtNode node = case node.stmt of
  SEmpty -> commentsNonEmpty node.comments
  _ -> true

printStmtNode :: StmtNode -> Doc
printStmtNode node =
  concat
    [ printLeadingComments node.comments.leading
    , printStmt node.stmt
    , printTrailingComments node.comments.trailing
    ]

printBlock :: Array StmtNode -> Array Comment -> Doc
printBlock rawStmts dangling =
  let
    stmts = Array.filter keepStmtNode rawStmts
    hasStmts = Array.length stmts > 0
    hasDang = Array.length dangling > 0
  in
    if not hasStmts && not hasDang then text "{}"
    else if not hasStmts then
      concat
        [ text "{"
        , indent (concat [ hardline, printStandaloneComments dangling ])
        , hardline
        , text "}"
        ]
    else
      concat
        [ text "{"
        , indent
            ( concat
                [ hardline
                , printStmtNodes stmts
                , if hasDang then concat [ hardline, printStandaloneComments dangling ] else empty
                ]
            )
        , hardline
        , text "}"
        ]

printStmt :: Stmt -> Doc
printStmt stmt = case stmt of
  SEmpty -> text ";"
  SBlock stmts dang -> printBlock stmts dang
  SImport r -> printImport r
  SExportNamed r -> printExportNamed r
  SExportDecl inner -> concat [ text "export ", printStmt inner ]
  SExportDefaultExpr e -> concat [ text "export default ", printExpr e, text ";" ]
  SExportDefaultDecl inner -> concat [ text "export default ", printStmt inner ]
  SVarDecl r -> printVarDecl r.kind r.decls true
  SFuncDecl r ->
    concat
      [ if r.async then text "async " else empty
      , text "function "
      , text r.name
      , printTypeParams r.typeParams
      , printParams r.params
      , printReturnType r.returnType
      , text " "
      , printBlock r.body r.danglingComments
      ]
  SInterfaceDecl r -> printInterface r
  STypeAliasDecl r -> printTypeAlias r
  SClassDecl r -> printClass r
  SIf r -> printIf r
  SFor r -> printFor r
  SForOf r ->
    let
      headDoc =
        concat
          [ text "for ("
          , text (varKindStr r.kind)
          , text " "
          , printPattern r.lhs
          , text (if r.isIn then " in " else " of ")
          , printExpr r.rhs
          , text ")"
          ]
    in
      printLoopWithBody headDoc r.body
  SWhile r ->
    let
      headDoc =
        group $ concat
          [ text "while ("
          , indent (concat [ softline, printCondTest r.test ])
          , softline
          , text ")"
          ]
    in
      printLoopWithBody headDoc r.body
  SSwitch r -> printSwitch r
  STry r -> printTry r
  SReturn Nothing -> text "return;"
  SReturn (Just e) -> printReturnExpr e
  SThrow e -> concat [ text "throw ", printExpr e, text ";" ]
  SBreak -> text "break;"
  SContinue -> text "continue;"
  SExpr e -> concat [ printExprGuarded GuardStmtStart e, text ";" ]

printLoopWithBody :: Doc -> StmtNode -> Doc
printLoopWithBody headDoc body = case body.stmt of
  SBlock _ _ -> concat [ headDoc, text " ", printStmtNode body ]
  SEmpty | not (commentsNonEmpty body.comments) -> concat [ headDoc, text ";" ]
  _ -> group $ concat [ headDoc, indent (concat [ line, printStmtNode body ]) ]

printReturnExpr :: Expr -> Doc
printReturnExpr e = case e of
  EBinary _ _ _ -> wrapReturn e
  ELogical _ _ _ -> wrapReturn e
  _ -> concat [ text "return ", printExpr e, text ";" ]
  where
  wrapReturn :: Expr -> Doc
  wrapReturn inner =
    group $ concat
      [ text "return "
      , ifBreak (text "(") empty
      , indent (concat [ softline, printExpr inner ])
      , softline
      , ifBreak (text ")") empty
      , text ";"
      ]

printImport :: { isType :: Boolean, defaultName :: Maybe String, namespaceName :: Maybe String, named :: Array ImportSpec, source :: String } -> Doc
printImport r =
  let
    prefix = if r.isType then text "import type " else text "import "
    srcDoc = text (formatJsString r.source '"')
    hasDefault = case r.defaultName of
      Just _ -> true
      Nothing -> false
    hasNs = case r.namespaceName of
      Just _ -> true
      Nothing -> false
    hasNamed = Array.length r.named > 0
  in
    if not hasDefault && not hasNs && not hasNamed then
      concat [ prefix, srcDoc, text ";" ]
    else
      let
        defPart = case r.defaultName of
          Just d -> text d
          Nothing -> empty
        commaAfterDef = if hasDefault && (hasNs || hasNamed) then text ", " else empty
        nsPart = case r.namespaceName of
          Just ns -> concat [ text "* as ", text ns ]
          Nothing -> empty
        namedPart =
          if hasNamed then
            group $ concat
              [ text "{"
              , indent
                  ( concat
                      [ line
                      , join (concat [ text ",", line ]) (map printImportSpec r.named)
                      , ifBreak (text ",") empty
                      ]
                  )
              , line
              , text "}"
              ]
          else empty
      in
        group $ concat [ prefix, defPart, commaAfterDef, nsPart, namedPart, text " from ", srcDoc, text ";" ]

printImportSpec :: ImportSpec -> Doc
printImportSpec sp =
  concat
    [ if sp.isType then text "type " else empty
    , text sp.imported
    , case sp.local of
        Just loc -> concat [ text " as ", text loc ]
        Nothing -> empty
    ]

printExportNamed :: { isType :: Boolean, specs :: Array ExportSpec, source :: Maybe String } -> Doc
printExportNamed r =
  let
    prefix = if r.isType then text "export type " else text "export "
    specDocs = map printExportSpec r.specs
    braces =
      if Array.length r.specs == 0 then text "{}"
      else
        group $ concat
          [ text "{"
          , indent (concat [ line, join (concat [ text ",", line ]) specDocs, ifBreak (text ",") empty ])
          , line
          , text "}"
          ]
    fromPart = case r.source of
      Just s -> concat [ text " from ", text (formatJsString s '"') ]
      Nothing -> empty
  in
    group $ concat [ prefix, braces, fromPart, text ";" ]

printExportSpec :: ExportSpec -> Doc
printExportSpec sp =
  concat
    [ text sp.local
    , case sp.exported of
        Just ex -> concat [ text " as ", text ex ]
        Nothing -> empty
    ]

varKindStr :: VarKind -> String
varKindStr VarConst = "const"
varKindStr VarLet = "let"
varKindStr VarVar = "var"

printVarDecl :: VarKind -> Array VarDeclarator -> Boolean -> Doc
printVarDecl kind decls withSemi =
  let
    semiDoc = if withSemi then text ";" else empty
    kw = text (varKindStr kind <> " ")
  in
    case Array.length decls of
      1 -> case Array.index decls 0 of
        Just d -> concat [ kw, printDeclarator d, semiDoc ]
        Nothing -> semiDoc
      _ ->
        let
          hasInit = Array.any (\d -> case d.init of
            Just _ -> true
            Nothing -> false) decls
          sep = if hasInit then concat [ text ",", hardline ] else concat [ text ",", line ]
        in
          group $ concat
            [ kw
            , indent (join sep (map printDeclarator decls))
            , semiDoc
            ]

printDeclarator :: VarDeclarator -> Doc
printDeclarator d = case d.init of
  Nothing -> printPattern d.pattern
  Just initExpr ->
    let
      lhsDoc = printPattern d.pattern
      lhsIsDestructuring = case d.pattern of
        PatObject _ _ -> true
        PatArray _ _ _ -> true
        _ -> false
    in
      if lhsIsDestructuring then
        group $ concat [ lhsDoc, text " = ", printExpr initExpr ]
      else case unwrapCommented initExpr of
        EObject _ -> concat [ lhsDoc, text " = ", printExpr initExpr ]
        EArray _ -> concat [ lhsDoc, text " = ", printExpr initExpr ]
        EArrow r -> case r.body of
          ArrowExpr (EArrow _) -> case initExpr of
            EArrow _ -> printCurriedArrowAssign lhsDoc initExpr
            _ -> concat [ lhsDoc, text " = ", printExpr initExpr ]
          _ -> concat [ lhsDoc, text " = ", printExpr initExpr ]
        EFunc r -> case initExpr of
          EFunc _ ->
            conditionalGroup
              [ concat [ lhsDoc, text " = ", printFuncExpr false r ]
              , concat [ lhsDoc, text " = ", printFuncExpr true r ]
              , concat [ lhsDoc, text " =", indent (concat [ hardline, printFuncExpr false r ]) ]
              ]
          _ -> concat [ lhsDoc, text " = ", printExpr initExpr ]
        ETemplate _ _ -> concat [ lhsDoc, text " = ", printExpr initExpr ]
        ECall r | isFuncExpr r.callee ->
          conditionalGroup
            [ concat [ lhsDoc, text " = ", printExpr initExpr ]
            , concat [ lhsDoc, text " =", indent (concat [ hardline, printExpr initExpr ]) ]
            ]
        ECall r | hasHuggedSingleArg r.args -> concat [ lhsDoc, text " = ", printExpr initExpr ]
        ECall r | not (isMemberChain (unwrapCommented initExpr)) ->
          if Array.length r.args > 0 then
            conditionalGroup
              [ concat [ lhsDoc, text " = ", printExpr initExpr ]
              , concat [ lhsDoc, text " = ", printCallWithBrokenArgs initExpr ]
              , concat [ lhsDoc, text " =", indent (concat [ hardline, printExpr initExpr ]) ]
              ]
          else
            group $ concat [ lhsDoc, text " =", indent (concat [ line, printExpr initExpr ]) ]
        EConditional test _ _ -> case initExpr of
          EConditional _ _ _ ->
            if isBinOrLogExpr test then
              group $ concat [ lhsDoc, text " =", indent (concat [ line, printTernary initExpr false ]) ]
            else
              conditionalGroup
                [ concat [ lhsDoc, text " = ", printTernaryWithBreak initExpr false false ]
                , concat [ lhsDoc, text " = ", printTernaryWithBreak initExpr false true ]
                , concat [ lhsDoc, text " =", indent (concat [ hardline, printTernaryWithBreak initExpr false false ]) ]
                ]
          _ -> group $ concat [ lhsDoc, text " =", indent (concat [ line, printExpr initExpr ]) ]
        EBinary _ _ _ ->
          group $ concat [ lhsDoc, text " =", indent (concat [ line, printExpr initExpr ]) ]
        ELogical _ _ _ ->
          group $ concat [ lhsDoc, text " =", indent (concat [ line, printExpr initExpr ]) ]
        EStr _ _ ->
          group $ concat [ lhsDoc, text " =", indent (concat [ line, printExpr initExpr ]) ]
        _ ->
          if isMemberChain (unwrapCommented initExpr) then
            concat [ lhsDoc, text " = ", printExpr initExpr ]
          else
            group $ concat [ lhsDoc, text " = ", printExpr initExpr ]
  where
  hasHuggedSingleArg :: Array Expr -> Boolean
  hasHuggedSingleArg args = case Array.length args of
    1 -> case Array.index args 0 of
      Just a -> shouldHugSingleArg a
      Nothing -> false
    _ -> false

  isBinOrLogExpr :: Expr -> Boolean
  isBinOrLogExpr (EBinary _ _ _) = true
  isBinOrLogExpr (ELogical _ _ _) = true
  isBinOrLogExpr _ = false

printCurriedArrowAssign :: Doc -> Expr -> Doc
printCurriedArrowAssign lhsDoc root =
  let
    Tuple sigDocs finalBody = collectArrowChain root []
    bodyDoc = case finalBody of
      ArrowBlock stmts dang -> concat [ text " ", printBlock stmts dang ]
      ArrowExpr (EObject o) -> concat [ text " (", printObjectExpr o, text ")" ]
      ArrowExpr e -> indent (concat [ line, printExprGuarded GuardArrowBody e ])
  in
    group $ concat
      [ lhsDoc
      , text " ="
      , indent
          ( concat
              [ line
              , group (join line sigDocs)
              , bodyDoc
              ]
          )
      ]
  where
  collectArrowChain :: Expr -> Array Doc -> Tuple (Array Doc) ArrowBody
  collectArrowChain e acc = case e of
    EArrow r ->
      let
        sig = concat
          [ if r.async then text "async " else empty
          , printArrowTypeParams r.typeParams
          , printParams r.params
          , printReturnType r.returnType
          , text " =>"
          ]
        acc' = Array.snoc acc sig
      in
        case r.body of
          ArrowExpr next@(EArrow _) -> collectArrowChain next acc'
          other -> Tuple acc' other
    _ -> Tuple acc (ArrowExpr e)

printInterface :: { name :: String, typeParams :: Array String, extends :: Array TypeExpr, fields :: Array TyField } -> Doc
printInterface r =
  let
    extDoc =
      if Array.length r.extends == 0 then empty
      else concat [ text " extends ", join (text ", ") (map printTypeExpr r.extends) ]
    body =
      if Array.length r.fields == 0 then text "{}"
      else
        concat
          [ text "{"
          , indent (concat [ hardline, join hardline (map printTyField r.fields) ])
          , hardline
          , text "}"
          ]
  in
    concat [ text "interface ", text r.name, printTypeParams r.typeParams, extDoc, text " ", body ]

printTyField :: TyField -> Doc
printTyField f =
  concat
    [ if f.readonly then text "readonly " else empty
    , text f.name
    , if f.optional then text "?" else empty
    , text ": "
    , printTypeExpr f.ty
    , text ";"
    ]

printTypeAlias :: { name :: String, typeParams :: Array String, ty :: TypeExpr } -> Doc
printTypeAlias r = case r.ty of
  TyUnion members ->
    group $ concat
      [ text "type "
      , text r.name
      , printTypeParams r.typeParams
      , text " ="
      , indent
          ( concat
              [ line
              , group $ concat
                  [ ifBreak (text "| ") empty
                  , join (concat [ line, text "| " ]) (map (\m -> align 2 (printTypeExpr m)) members)
                  ]
              ]
          )
      , text ";"
      ]
  _ ->
    group $ concat
      [ text "type "
      , text r.name
      , printTypeParams r.typeParams
      , text " = "
      , printTypeExpr r.ty
      , text ";"
      ]

printClass :: { name :: String, typeParams :: Array String, superClass :: Maybe String, members :: Array ClassMember } -> Doc
printClass r =
  let
    extDoc = case r.superClass of
      Just s -> concat [ text " extends ", text s ]
      Nothing -> empty
    body =
      if Array.length r.members == 0 then text "{}"
      else
        concat
          [ text "{"
          , indent (concat [ hardline, join hardline (map printClassMember r.members) ])
          , hardline
          , text "}"
          ]
  in
    concat [ text "class ", text r.name, printTypeParams r.typeParams, extDoc, text " ", body ]

printClassMember :: ClassMember -> Doc
printClassMember m = case m of
  ClassField r ->
    concat
      [ printLeadingComments r.comments.leading
      , if r.isStatic then text "static " else empty
      , if r.isReadonly then text "readonly " else empty
      , text r.name
      , if r.optional then text "?" else empty
      , case r.ty of
          Just t -> concat [ text ": ", printTypeExpr t ]
          Nothing -> empty
      , case r.init of
          Just e -> concat [ text " = ", printExpr e ]
          Nothing -> empty
      , text ";"
      , printTrailingComments r.comments.trailing
      ]
  ClassMethod r ->
    concat
      [ printLeadingComments r.comments.leading
      , if r.isStatic then text "static " else empty
      , if r.async then text "async " else empty
      , text r.name
      , printTypeParams r.typeParams
      , printParams r.params
      , printReturnType r.returnType
      , text " "
      , printBlock r.body r.danglingComments
      , printTrailingComments r.comments.trailing
      ]

printIf :: { test :: Expr, consequent :: StmtNode, alternate :: Maybe StmtNode } -> Doc
printIf r =
  let
    headDoc =
      group $ concat
        [ text "if ("
        , indent (concat [ softline, printCondTest r.test ])
        , softline
        , text ")"
        ]
    consIsBlock = case r.consequent.stmt of
      SBlock _ _ -> true
      _ -> false
    consIsBareEmpty = case r.consequent.stmt of
      SEmpty -> not (commentsNonEmpty r.consequent.comments)
      _ -> false
    ifPart =
      if consIsBlock then
        concat [ headDoc, text " ", printStmtNode r.consequent ]
      else if consIsBareEmpty then
        concat [ headDoc, text ";" ]
      else
        group $ concat [ headDoc, indent (concat [ line, printStmtNode r.consequent ]) ]
    elseSep =
      if consIsBlock then text " "
      else hardline
    altDoc = case r.alternate of
      Nothing -> empty
      Just altNode -> case altNode.stmt of
        SIf _ -> concat [ elseSep, text "else ", printStmtNode altNode ]
        SBlock _ _ -> concat [ elseSep, text "else ", printStmtNode altNode ]
        SEmpty | not (commentsNonEmpty altNode.comments) -> concat [ elseSep, text "else;" ]
        _ -> concat [ elseSep, group $ concat [ text "else", indent (concat [ line, printStmtNode altNode ]) ] ]
  in
    concat [ ifPart, altDoc ]

printFor :: { init :: Maybe ForInit, test :: Maybe Expr, update :: Maybe Expr, body :: StmtNode } -> Doc
printFor r =
  let
    initDoc = case r.init of
      Nothing -> empty
      Just (ForInitVar k ds) -> printVarDecl k ds false
      Just (ForInitExpr e) -> printExpr e
    testDoc = case r.test of
      Nothing -> empty
      Just e -> printExpr e
    updDoc = case r.update of
      Nothing -> empty
      Just e -> printExpr e
    headDoc =
      group $ concat
        [ text "for ("
        , indent
            ( concat
                [ softline
                , initDoc
                , text ";"
                , if r.test == Nothing then empty else concat [ line, testDoc ]
                , text ";"
                , if r.update == Nothing then empty else concat [ line, updDoc ]
                ]
            )
        , softline
        , text ")"
        ]
  in
    printLoopWithBody headDoc r.body

printSwitch :: { discriminant :: Expr, cases :: Array SwitchCase, danglingComments :: Array Comment } -> Doc
printSwitch r =
  let
    hasCases = Array.length r.cases > 0
    hasDang = Array.length r.danglingComments > 0
  in
    concat
      [ group $ concat
          [ text "switch ("
          , indent (concat [ softline, printExpr r.discriminant ])
          , softline
          , text ") {"
          ]
      , if not hasCases && not hasDang then
          concat [ hardline, text "}" ]
        else if not hasCases then
          concat
            [ indent (concat [ hardline, printStandaloneComments r.danglingComments ])
            , hardline
            , text "}"
            ]
        else
          concat
            [ indent
                ( concat
                    [ hardline
                    , join hardline (map printSwitchCase r.cases)
                    , if hasDang then concat [ hardline, printStandaloneComments r.danglingComments ] else empty
                    ]
                )
            , hardline
            , text "}"
            ]
      ]

printSwitchCase :: SwitchCase -> Doc
printSwitchCase sc =
  let
    header = case sc.test of
      Just e -> concat [ text "case ", printExpr e, text ":" ]
      Nothing -> text "default:"
  in
    if Array.length sc.consequent == 0 then header
    else concat [ header, indent (concat [ hardline, printStmtNodes sc.consequent ]) ]

printTry :: { block :: Array StmtNode, blockDangling :: Array Comment, catchParam :: Maybe String, catchBlock :: Maybe (Array StmtNode), catchDangling :: Array Comment, finallyBlock :: Maybe (Array StmtNode), finallyDangling :: Array Comment } -> Doc
printTry r =
  concat
    [ text "try "
    , printBlock r.block r.blockDangling
    , case r.catchBlock of
        Nothing -> empty
        Just cStmts ->
          concat
            [ text " catch"
            , case r.catchParam of
                Just p -> concat [ text " (", text p, text ")" ]
                Nothing -> empty
            , text " "
            , printBlock cStmts r.catchDangling
            ]
    , case r.finallyBlock of
        Nothing -> empty
        Just fStmts -> concat [ text " finally ", printBlock fStmts r.finallyDangling ]
    ]

-- Type Expressions
printTypeParams :: Array String -> Doc
printTypeParams tps =
  if Array.length tps == 0 then empty
  else
    group $ concat
      [ text "<"
      , indent
          ( concat
              [ softline
              , join (concat [ text ",", line ]) (map text tps)
              , ifBreak (text ",") empty
              ]
          )
      , softline
      , text ">"
      ]

-- | In TypeScript/TSX, Prettier emits a trailing comma on single-parameter
-- | generic arrow functions without an `extends` constraint (`<T,>(x: T) => x`).
printArrowTypeParams :: Array String -> Doc
printArrowTypeParams tps =
  if Array.length tps == 0 then empty
  else group (printArrowTypeParamsUngrouped tps)

printArrowTypeParamsUngrouped :: Array String -> Doc
printArrowTypeParamsUngrouped tps =
  case tps of
    [] -> empty
    [ single ] | CU.indexOf (StrPat.Pattern " extends ") single == Nothing ->
      concat
        [ text "<"
        , indent (concat [ softline, text single, text "," ])
        , softline
        , text ">"
        ]
    _ ->
      concat
        [ text "<"
        , indent
            ( concat
                [ softline
                , join (concat [ text ",", line ]) (map text tps)
                , ifBreak (text ",") empty
                ]
            )
        , softline
        , text ">"
        ]

printReturnType :: Maybe TypeExpr -> Doc
printReturnType Nothing = empty
printReturnType (Just ty) = concat [ text ": ", printTypeExpr ty ]

isSimpleTypeExpr :: TypeExpr -> Boolean
isSimpleTypeExpr ty = case ty of
  TyName _ [] -> true
  TyLiteral _ -> true
  _ -> false

printTypeExpr :: TypeExpr -> Doc
printTypeExpr ty = case ty of
  TyName name [] -> text name
  TyName name [ single ] | isSimpleTypeExpr single ->
    concat [ text name, text "<", printTypeExpr single, text ">" ]
  TyName name args ->
    group $ concat
      [ text name
      , text "<"
      , indent (concat [ softline, join (concat [ text ",", line ]) (map printTypeExpr args) ])
      , softline
      , text ">"
      ]
  TyArray inner -> case inner of
    TyUnion _ ->
      group $ concat [ text "(", indent (concat [ softline, printTypeExpr inner ]), softline, text ")[]" ]
    TyIntersection _ ->
      group $ concat [ text "(", indent (concat [ softline, printTypeExpr inner ]), softline, text ")[]" ]
    TyFunc _ _ ->
      group $ concat [ text "(", indent (concat [ softline, printTypeExpr inner ]), softline, text ")[]" ]
    _ -> concat [ printTypeExpr inner, text "[]" ]
  TyUnion members ->
    group $ join (concat [ line, text "| " ]) (map printTypeExpr members)
  TyIntersection members ->
    group $ join (concat [ line, text "& " ]) (map printTypeExpr members)
  TyObject fields ->
    if Array.length fields == 0 then text "{}"
    else
      group $ concat
        [ text "{"
        , indent (concat [ line, join (concat [ text ";", line ]) (map printInlineTyField fields), ifBreak (text ";") empty ])
        , line
        , text "}"
        ]
  TyTuple elems ->
    if Array.length elems == 0 then text "[]"
    else
      group $ concat
        [ text "["
        , indent (concat [ softline, join (concat [ text ",", line ]) (map printTypeExpr elems), ifBreak (text ",") empty ])
        , softline
        , text "]"
        ]
  TyFunc params ret ->
    let
      hasRest = case Array.last params of
        Just p -> p.rest
        Nothing -> false
    in
      group $ concat
        [ text "("
        , indent
            ( concat
                [ softline
                , join (concat [ text ",", line ]) (map printTyParam params)
                , if hasRest then empty else ifBreak (text ",") empty
                ]
            )
        , softline
        , text ") => "
        , printTypeExpr ret
        ]
  TyLiteral s -> text s
  TyParen inner ->
    group $ concat [ text "(", indent (concat [ softline, printTypeExpr inner ]), softline, text ")" ]

printInlineTyField :: TyField -> Doc
printInlineTyField f =
  concat
    [ if f.readonly then text "readonly " else empty
    , text f.name
    , if f.optional then text "?" else empty
    , text ": "
    , printTypeExpr f.ty
    ]

printTyParam :: TyParam -> Doc
printTyParam p =
  concat
    [ if p.rest then text "..." else empty
    , text p.name
    , if p.optional then text "?" else empty
    , text ": "
    , printTypeExpr p.ty
    ]

-- Patterns & Parameters
printPattern :: Pattern -> Doc
printPattern pat = case pat of
  PatIdent name mTy ->
    concat [ text name, printOptTy mTy ]
  PatObject props mTy ->
    let
      hasRest = case Array.last props of
        Just (ObjPatRest _) -> true
        _ -> false
      hasNestedPat = Array.any isNestedObjPatProp props
      body =
        if Array.length props == 0 then text "{}"
        else
          groupWith { id: Nothing, shouldBreak: hasNestedPat } $ concat
            [ text "{"
            , indent
                ( concat
                    [ line
                    , join (concat [ text ",", line ]) (map printObjPatProp props)
                    , if hasRest then empty else ifBreak (text ",") empty
                    ]
                )
            , line
            , text "}"
            ]
    in
      concat [ body, printOptTy mTy ]
  PatArray elems mRest mTy ->
    let
      elemDocs = map printPattern elems
      allDocs = case mRest of
        Just r -> Array.snoc elemDocs (concat [ text "...", text r ])
        Nothing -> elemDocs
      hasRest = case mRest of
        Just _ -> true
        Nothing -> false
      body =
        if Array.length allDocs == 0 then text "[]"
        else
          group $ concat
            [ text "["
            , indent
                ( concat
                    [ softline
                    , join (concat [ text ",", line ]) allDocs
                    , if hasRest then empty else ifBreak (text ",") empty
                    ]
                )
            , softline
            , text "]"
            ]
    in
      concat [ body, printOptTy mTy ]
  PatDefault inner def ->
    concat [ printPattern inner, text " = ", printExpr def ]
  where
  printOptTy :: Maybe TypeExpr -> Doc
  printOptTy Nothing = empty
  printOptTy (Just ty) = concat [ text ": ", printTypeExpr ty ]

  isNestedObjPatProp :: ObjPatProp -> Boolean
  isNestedObjPatProp prop = case prop of
    ObjPatKey _ (Just (PatObject _ _)) _ -> true
    ObjPatKey _ (Just (PatArray _ _ _)) _ -> true
    _ -> false

printObjPatProp :: ObjPatProp -> Doc
printObjPatProp prop = case prop of
  ObjPatRest name -> concat [ text "...", text name ]
  ObjPatKey k mPat mDef ->
    concat
      [ text k
      , case mPat of
          Just p -> concat [ text ": ", printPattern p ]
          Nothing -> empty
      , case mDef of
          Just d -> concat [ text " = ", printExpr d ]
          Nothing -> empty
      ]

printParamsUngrouped :: Array Param -> Doc
printParamsUngrouped params =
  if Array.length params == 0 then text "()"
  else
    let
      hasRest = case Array.last params of
        Just p -> p.rest
        Nothing -> false
    in
      concat
        [ text "("
        , indent
            ( concat
                [ softline
                , join (concat [ text ",", line ]) (map printParam params)
                , if hasRest then empty else ifBreak (text ",") empty
                ]
            )
        , softline
        , text ")"
        ]

printParams :: Array Param -> Doc
printParams params = printParamsWithBreak false params

printParamsWithBreak :: Boolean -> Array Param -> Doc
printParamsWithBreak forceBreak params =
  if Array.length params == 0 then text "()"
  else groupWith { id: Nothing, shouldBreak: forceBreak } (printParamsUngrouped params)

printParam :: Param -> Doc
printParam p =
  let
    patDoc = case p.pattern of
      PatIdent name mTy ->
        concat
          [ text name
          , if p.optional then text "?" else empty
          , case mTy of
              Just ty -> concat [ text ": ", printTypeExpr ty ]
              Nothing -> empty
          ]
      other -> printPattern other
  in
    concat
      [ if p.rest then text "..." else empty
      , patDoc
      , case p.defaultVal of
          Just d -> concat [ text " = ", printExpr d ]
          Nothing -> empty
      ]

-- Expressions
data LeftGuard
  = GuardNone
  | GuardArrowBody
  | GuardStmtStart

derive instance eqLeftGuard :: Eq LeftGuard

printExpr :: Expr -> Doc
printExpr expr = printExprGuarded GuardNone expr

unwrapCommented :: Expr -> Expr
unwrapCommented (ECommented _ _ inner) = unwrapCommented inner
unwrapCommented e = e

isFuncExpr :: Expr -> Boolean
isFuncExpr e = case unwrapCommented e of
  EFunc _ -> true
  _ -> false

isNumericExpr :: Expr -> Boolean
isNumericExpr e = case unwrapCommented e of
  ENum _ -> true
  _ -> false

isAwaitExpr :: Expr -> Boolean
isAwaitExpr e = case unwrapCommented e of
  EAwait _ -> true
  _ -> false

isUnaryAwaitOrUpdate :: Expr -> Boolean
isUnaryAwaitOrUpdate e = case unwrapCommented e of
  EUnary _ _ -> true
  EAwait _ -> true
  EUpdate _ _ _ -> true
  _ -> false

startsWithObject :: Expr -> Boolean
startsWithObject e = case unwrapCommented e of
  EObject _ -> true
  EMember r -> startsWithObject r.object
  EIndex r -> startsWithObject r.object
  ECall r -> startsWithObject r.callee
  EBinary _ l _ -> startsWithObject l
  ELogical _ l _ -> startsWithObject l
  EConditional c _ _ -> startsWithObject c
  EAs inner _ -> startsWithObject inner
  EUpdate _ false arg -> startsWithObject arg
  _ -> false

printMemberObjectGuarded :: LeftGuard -> Expr -> Doc
printMemberObjectGuarded guard obj =
  if isNumericExpr obj || exprPrec obj < 14 then
    concat [ text "(", printExpr obj, text ")" ]
  else
    printExprGuarded guard obj

printCalleeGuarded :: LeftGuard -> Expr -> Doc
printCalleeGuarded guard callee =
  if isFuncExpr callee || exprPrec callee < 14 then
    concat [ text "(", printExpr callee, text ")" ]
  else
    printExprGuarded guard callee

printExprGuarded :: LeftGuard -> Expr -> Doc
printExprGuarded guard expr = case expr of
  EIdent name -> text name
  EThis -> text "this"
  ENum raw -> text (formatJsNumber raw)
  EStr inner q -> text (formatJsString inner q)
  EBool true -> text "true"
  EBool false -> text "false"
  ENull -> text "null"
  ETemplate quasis exprs -> printTemplate quasis exprs
  EArray r -> printArrayExpr r
  EObject r ->
    if guard /= GuardNone then
      concat [ text "(", printObjectExpr r, text ")" ]
    else
      printObjectExpr r
  EArrow r -> printArrowExpr r
  EFunc r ->
    if guard == GuardStmtStart then
      concat [ text "(", printFuncExpr false r, text ")" ]
    else
      printFuncExpr false r
  EMember _ ->
    if isMemberChain expr then printMemberChainGuarded guard expr
    else printMemberSimpleGuarded guard expr
  EIndex r ->
    concat
      [ printMemberObjectGuarded guard r.object
      , text (if r.optional then "?.[" else "[")
      , printExpr r.index
      , text "]"
      ]
  ECall _ ->
    if isMemberChain expr then printMemberChainGuarded guard expr
    else printCallSimpleGuarded guard expr
  ENew r ->
    concat
      [ text "new "
      , printCalleeGuarded GuardNone r.callee
      , printCallTypeArgsDoc r.typeArgs
      , printCallArgs r.args
      ]
  EUnary op arg ->
    let
      needsSpace = op == "typeof" || op == "void" || op == "delete"
      sep = if needsSpace then " " else ""
    in
      concat [ text (op <> sep), printSubExpr 13 arg ]
  EUpdate op isPrefix arg ->
    if isPrefix then concat [ text op, printSubExpr 13 arg ]
    else concat [ printMemberObjectGuarded guard arg, text op ]
  EAwait arg -> concat [ text "await ", printSubExpr 13 arg ]
  ESpread arg -> concat [ text "...", printExpr arg ]
  EBinary _ _ _ -> printBinaryChainGuarded guard expr
  ELogical _ _ _ -> printBinaryChainGuarded guard expr
  EAssign op lhs rhs ->
    if guard == GuardStmtStart && startsWithObject lhs then
      concat [ text "(", group $ concat [ printExpr lhs, text (" " <> op), indent (concat [ line, printExpr rhs ]) ], text ")" ]
    else
      group $ concat [ printExprGuarded guard lhs, text (" " <> op), indent (concat [ line, printExpr rhs ]) ]
  EConditional _ _ _ -> printTernaryGuarded guard expr false false
  EAs inner ty ->
    let
      lhs = case unwrapCommented inner of
        EAs _ _ -> printExprGuarded guard inner
        _ ->
          if exprPrec inner < 8 then
            concat [ text "(", indent (printExpr inner), text ")" ]
          else
            printExprGuarded guard inner
    in
      concat [ lhs, text " as ", printTypeExpr ty ]
  ECommented c startLine inner ->
    concat
      [ printLeadingCommentsForLine startLine c.leading
      , printExprGuarded guard inner
      , printTrailingComments c.trailing
      ]

printFuncExpr :: Boolean -> { async :: Boolean, name :: Maybe String, typeParams :: Array String, params :: Array Param, returnType :: Maybe TypeExpr, body :: Array StmtNode, danglingComments :: Array Comment } -> Doc
printFuncExpr breakParams r =
  concat
    [ if r.async then text "async " else empty
    , text "function"
    , case r.name of
        Just n -> text (" " <> n)
        Nothing -> text " "
    , printTypeParams r.typeParams
    , printParamsWithBreak breakParams r.params
    , printReturnType r.returnType
    , text " "
    , printBlock r.body r.danglingComments
    ]

printTemplate :: Array String -> Array Expr -> Doc
printTemplate quasis exprs =
  let
    n = Array.length exprs
  in
    concat $ ST.run do
      out <- STArray.new
      void $ STArray.push (text "`") out
      case Array.index quasis 0 of
        Just q0 -> void $ STArray.push (text q0) out
        Nothing -> pure unit
      ST.for 0 n \i -> do
        case Array.index exprs i of
          Just e -> do
            void $ STArray.push (text "${") out
            void $ STArray.push (printExpr e) out
            void $ STArray.push (text "}") out
          Nothing -> pure unit
        case Array.index quasis (i + 1) of
          Just qi -> void $ STArray.push (text qi) out
          Nothing -> pure unit
      void $ STArray.push (text "`") out
      STArray.unsafeFreeze out

printArrayExpr :: { elements :: Array ArrayElem, multiline :: Boolean, danglingComments :: Array Comment } -> Doc
printArrayExpr r =
  let
    n = Array.length r.elements
    hasDang = Array.length r.danglingComments > 0
    hasBreakingComment = hasDang || Array.any elemNeedsBreak r.elements
  in
    if n == 0 && not hasDang then text "[]"
    else if n == 0 then
      concat
        [ text "["
        , indent (concat [ hardline, printStandaloneComments r.danglingComments ])
        , hardline
        , text "]"
        ]
    else if n > 1 && allNumericArrayElems r.elements && not hasBreakingComment then
      printConciseJsNumericArray r.elements
    else
      let
        shouldBreak = hasBreakingComment || (n > 1 && (allMultiJsArrays r.elements || allMultiJsObjects r.elements))
        bodyDoc = printArrayElemsDoc r.elements
      in
        groupWith { id: Nothing, shouldBreak } $ concat
          [ text "["
          , indent
              ( concat
                  [ softline
                  , bodyDoc
                  , ifBreak (text ",") empty
                  , if hasDang then concat [ hardline, printStandaloneComments r.danglingComments ] else empty
                  ]
              )
          , softline
          , text "]"
          ]

elemNeedsBreak :: ArrayElem -> Boolean
elemNeedsBreak el =
  el.blankLineBefore
    || Array.length el.comments.trailing > 0
    || Array.any (\c -> c.kind == LineComment || c.endLine < el.startLine) el.comments.leading

printArrayElemsDoc :: Array ArrayElem -> Doc
printArrayElemsDoc elems =
  let
    n = Array.length elems
  in
    concat $ ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        case Array.index elems i of
          Just el -> do
            when (i > 0) do
              void $ STArray.push (text ",") out
              if el.blankLineBefore then do
                void $ STArray.push hardline out
                void $ STArray.push hardline out
              else
                void $ STArray.push line out
            void $ STArray.push (printLeadingCommentsForLine el.startLine el.comments.leading) out
            void $ STArray.push (printExpr el.expr) out
            void $ STArray.push (printTrailingAfterCommaComments el.comments.trailing) out
          Nothing -> pure unit
      STArray.unsafeFreeze out

printConciseJsNumericArray :: Array ArrayElem -> Doc
printConciseJsNumericArray elems =
  let
    n = Array.length elems
    parts = ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        case Array.index elems i of
          Just el -> do
            let
              itemDoc =
                concat
                  [ printLeadingCommentsForLine el.startLine el.comments.leading
                  , printExpr el.expr
                  ]
            if i < n - 1 then do
              void $ STArray.push (concat [ itemDoc, text "," ]) out
              void $ STArray.push line out
            else
              void $ STArray.push itemDoc out
          Nothing -> pure unit
      STArray.unsafeFreeze out
  in
    group $ concat
      [ text "["
      , indent (concat [ softline, fill parts, ifBreak (text ",") empty ])
      , softline
      , text "]"
      ]

allNumericArrayElems :: Array ArrayElem -> Boolean
allNumericArrayElems = Array.all (\el -> isNum el.expr)
  where
  isNum (ENum _) = true
  isNum (EUnary "-" (ENum _)) = true
  isNum _ = false

allMultiJsArrays :: Array ArrayElem -> Boolean
allMultiJsArrays = Array.all (\el -> f el.expr)
  where
  f (EArray r) = Array.length r.elements > 1
  f _ = false

allMultiJsObjects :: Array ArrayElem -> Boolean
allMultiJsObjects = Array.all (\el -> f el.expr)
  where
  f (EObject r) = Array.length r.properties > 1
  f _ = false

printObjectExpr :: { properties :: Array ObjProp, multiline :: Boolean, danglingComments :: Array Comment } -> Doc
printObjectExpr r =
  let
    n = Array.length r.properties
    hasDang = Array.length r.danglingComments > 0
  in
    if n == 0 && not hasDang then text "{}"
    else if n == 0 then
      concat
        [ text "{"
        , indent (concat [ hardline, printStandaloneComments r.danglingComments ])
        , hardline
        , text "}"
        ]
    else
      let
        propDocs = map printObjProp r.properties
        hasComments = hasDang || Array.any propHasComments r.properties
        shouldBreak = r.multiline || hasComments
      in
        groupWith { id: Nothing, shouldBreak } $ concat
          [ text "{"
          , indent
              ( concat
                  [ line
                  , join (concat [ text ",", line ]) propDocs
                  , ifBreak (text ",") empty
                  , if hasDang then concat [ hardline, printStandaloneComments r.danglingComments ] else empty
                  ]
              )
          , line
          , text "}"
          ]

propHasComments :: ObjProp -> Boolean
propHasComments p = case p of
  PropKV r -> commentsNonEmpty r.comments
  PropMethod r -> commentsNonEmpty r.comments
  PropSpread r -> commentsNonEmpty r.comments

commentsNonEmpty :: Comments -> Boolean
commentsNonEmpty c = Array.length c.leading > 0 || Array.length c.trailing > 0

printObjProp :: ObjProp -> Doc
printObjProp prop = case prop of
  PropKV r ->
    let
      isHuggedVal = case r.value of
        EObject _ -> true
        EArray _ -> true
        EArrow _ -> true
        EFunc _ -> true
        _ -> false
      core =
        if r.shorthand then printPropKey r.key
        else if isHuggedVal then concat [ printPropKey r.key, text ": ", printExpr r.value ]
        else group $ concat [ printPropKey r.key, text ":", indent (concat [ line, printExpr r.value ]) ]
    in
      concat [ printLeadingComments r.comments.leading, core, printTrailingComments r.comments.trailing ]
  PropMethod r ->
    let
      core = concat
        [ if r.async then text "async " else empty
        , printPropKey r.key
        , printTypeParams r.typeParams
        , printParams r.params
        , printReturnType r.returnType
        , text " "
        , printBlock r.body r.danglingComments
        ]
    in
      concat [ printLeadingComments r.comments.leading, core, printTrailingComments r.comments.trailing ]
  PropSpread r ->
    concat [ printLeadingComments r.comments.leading, text "...", printExpr r.expr, printTrailingComments r.comments.trailing ]

printPropKey :: PropKey -> Doc
printPropKey k = case k of
  KeyIdent name -> text name
  KeyString s q -> text (formatJsString s q)
  KeyNumber n -> text (formatJsNumber n)
  KeyComputed e -> concat [ text "[", printExpr e, text "]" ]

printArrowExpr :: { async :: Boolean, typeParams :: Array String, params :: Array Param, returnType :: Maybe TypeExpr, body :: ArrowBody } -> Doc
printArrowExpr r =
  let
    headParams =
      if Array.length r.typeParams > 0 then
        group $ concat [ printArrowTypeParams r.typeParams, printParamsUngrouped r.params ]
      else
        printParams r.params
    sig = concat
      [ if r.async then text "async " else empty
      , headParams
      , printReturnType r.returnType
      , text " =>"
      ]
  in
    case r.body of
      ArrowBlock stmts dang ->
        concat [ sig, text " ", printBlock stmts dang ]
      ArrowExpr (EObject o) ->
        concat [ sig, text " (", printObjectExpr o, text ")" ]
      ArrowExpr (EConditional test cons alt) ->
        let
          wrapFlat = not (startsWithObject test)
        in
          concat
            [ sig
            , group $ indent
                ( concat
                    [ line
                    , if wrapFlat then ifBreak empty (text "(") else empty
                    , printTernaryGuarded GuardArrowBody (EConditional test cons alt) false false
                    , if wrapFlat then ifBreak empty (text ")") else empty
                    ]
                )
            ]
      ArrowExpr bodyExpr ->
        concat
          [ sig
          , group $ indent (concat [ line, printExprGuarded GuardArrowBody bodyExpr ])
          ]

-- Method Chains (Prettier's `printMemberChain`)
data ChainLink
  = LinkCall (Array { prop :: String, optional :: Boolean }) (Array TypeExpr) (Array Expr) Boolean
  | LinkTailProp String Boolean

isMemberChain :: Expr -> Boolean
isMemberChain expr =
  let
    info = collectChain expr
  in
    info.callCount >= 3

collectChain :: Expr -> { root :: Expr, links :: Array ChainLink, callCount :: Int, hasComplexArg :: Boolean }
collectChain expr =
  let
    Tuple root rawSteps = peel expr []
    Tuple links stats = groupSteps rawSteps
  in
    { root, links, callCount: stats.calls, hasComplexArg: stats.complex }
  where
  peel :: Expr -> Array RawStep -> Tuple Expr (Array RawStep)
  peel cur acc = case cur of
    ECall r ->
      case r.callee of
        EMember m ->
          peel m.object (Array.cons (StepPropCall m.property m.optional r.typeArgs r.args r.optional) acc)
        _ -> Tuple cur acc
    EMember m ->
      peel m.object (Array.cons (StepProp m.property m.optional) acc)
    _ -> Tuple cur acc

  groupSteps :: Array RawStep -> Tuple (Array ChainLink) { calls :: Int, complex :: Boolean }
  groupSteps steps =
    let
      go idx pendingProps accLinks calls complex =
        case Array.index steps idx of
          Nothing ->
            let
              tailLinks = map (\p -> LinkTailProp p.prop p.optional) pendingProps
            in
              Tuple (accLinks <> tailLinks) { calls, complex }
          Just (StepProp prop opt) ->
            go (idx + 1) (Array.snoc pendingProps { prop, optional: opt }) accLinks calls complex
          Just (StepPropCall prop mOpt tArgs args cOpt) ->
            let
              props = Array.snoc pendingProps { prop, optional: mOpt }
              link = LinkCall props tArgs args cOpt
              cpx = complex || Array.any isComplexChainArg args
            in
              go (idx + 1) [] (Array.snoc accLinks link) (calls + 1) cpx
    in
      go 0 [] [] 0 false

data RawStep
  = StepProp String Boolean
  | StepPropCall String Boolean (Array TypeExpr) (Array Expr) Boolean

isComplexChainArg :: Expr -> Boolean
isComplexChainArg e = case e of
  EArrow _ -> true
  EFunc _ -> true
  EObject _ -> true
  EArray _ -> true
  _ -> false

printMemberChainGuarded :: LeftGuard -> Expr -> Doc
printMemberChainGuarded guard expr =
  let
    info = collectChain expr
    shouldBreak = info.callCount >= 3 && info.hasComplexArg
    rootDoc = printMemberObjectGuarded guard info.root
    headAndTail = case Array.uncons info.links of
      Nothing -> { head: rootDoc, tail: [] }
      Just { head: firstLink, tail: restLinks } ->
        -- Prettier keeps root + first call on the first line when root is a simple ident
        -- unless the chain has >= 3 calls and breaks. Non-ident roots (like `(1)`) break
        -- before the first method link.
        if (shouldBreak && isSimpleRoot info.root) || not (isSimpleRoot info.root) then
          { head: rootDoc, tail: info.links }
        else
          { head: concat [ rootDoc, printChainLink firstLink ], tail: restLinks }
  in
    groupWith { id: Nothing, shouldBreak } $ concat
      [ headAndTail.head
      , indent (concat (map (\lnk -> concat [ softline, printChainLink lnk ]) headAndTail.tail))
      ]

isSimpleRoot :: Expr -> Boolean
isSimpleRoot (EIdent _) = true
isSimpleRoot EThis = true
isSimpleRoot _ = false

printChainLink :: ChainLink -> Doc
printChainLink link = case link of
  LinkTailProp prop opt -> text ((if opt then "?." else ".") <> prop)
  LinkCall props tArgs args cOpt ->
    concat
      [ concat (map (\p -> text ((if p.optional then "?." else ".") <> p.prop)) props)
      , if cOpt then text "?." else empty
      , printCallTypeArgsDoc tArgs
      , printCallArgs args
      ]

printMemberSimpleGuarded :: LeftGuard -> Expr -> Doc
printMemberSimpleGuarded guard expr = case expr of
  EMember r ->
    concat [ printMemberObjectGuarded guard r.object, text (if r.optional then "?." else "."), text r.property ]
  _ -> printExprGuarded guard expr

printCallSimpleGuarded :: LeftGuard -> Expr -> Doc
printCallSimpleGuarded guard expr = case expr of
  ECall r ->
    concat
      [ printCalleeGuarded guard r.callee
      , if r.optional then text "?." else empty
      , printCallTypeArgsDoc r.typeArgs
      , printCallArgs r.args
      ]
  _ -> printExprGuarded guard expr

printCallWithBrokenArgs :: Expr -> Doc
printCallWithBrokenArgs expr = case expr of
  ECommented c startLine inner ->
    concat
      [ printLeadingCommentsForLine startLine c.leading
      , printCallWithBrokenArgs inner
      , printTrailingComments c.trailing
      ]
  ECall r ->
    concat
      [ printCalleeGuarded GuardNone r.callee
      , if r.optional then text "?." else empty
      , printCallTypeArgsDoc r.typeArgs
      , printCallArgsWithBreak true r.args
      ]
  _ -> printExpr expr

printCallTypeArgsDoc :: Array TypeExpr -> Doc
printCallTypeArgsDoc tArgs =
  case tArgs of
    [] -> empty
    [ single ] | isSimpleTypeExpr single ->
      concat [ text "<", printTypeExpr single, text ">" ]
    _ ->
      group $ concat
        [ text "<"
        , indent (concat [ softline, join (concat [ text ",", line ]) (map printTypeExpr tArgs) ])
        , softline
        , text ">"
        ]

printCallArgs :: Array Expr -> Doc
printCallArgs args = printCallArgsWithBreak false args

printCallArgsWithBreak :: Boolean -> Array Expr -> Doc
printCallArgsWithBreak forceBreak args =
  case Array.length args of
    0 -> text "()"
    1 -> case Array.index args 0 of
      Just single | not forceBreak && shouldHugSingleArg single ->
        case single of
          EObject r | Array.length r.properties > 0 ->
            conditionalGroup
              [ concat [ text "(", printObjectExpr r, text ")" ]
              , concat [ text "(", printObjectExpr (r { multiline = true }), text ")" ]
              , concat
                  [ text "("
                  , indent (concat [ hardline, printObjectExpr r, text "," ])
                  , hardline
                  , text ")"
                  ]
              ]
          _ ->
            concat [ text "(", printExpr single, text ")" ]
      Just single ->
        groupWith { id: Nothing, shouldBreak: forceBreak } $ concat
          [ text "("
          , indent (concat [ softline, printExpr single, ifBreak (text ",") empty ])
          , softline
          , text ")"
          ]
      Nothing -> text "()"
    _ ->
      groupWith { id: Nothing, shouldBreak: forceBreak } $ concat
        [ text "("
        , indent
            ( concat
                [ softline
                , join (concat [ text ",", line ]) (map printExpr args)
                , ifBreak (text ",") empty
                ]
            )
        , softline
        , text ")"
        ]

shouldHugSingleArg :: Expr -> Boolean
shouldHugSingleArg e = case e of
  EObject _ -> true
  EArray _ -> true
  EArrow r -> case r.body of
    ArrowBlock _ _ -> true
    ArrowExpr (EObject _) -> true
    ArrowExpr (EArray _) -> true
    _ -> false
  EFunc _ -> true
  _ -> false

-- Ternaries (Prettier-faithful nested ternary indentation and flat parens)
printTernary :: Expr -> Boolean -> Doc
printTernary expr isNestedAlt = printTernaryGuarded GuardNone expr isNestedAlt false

printTernaryWithBreak :: Expr -> Boolean -> Boolean -> Doc
printTernaryWithBreak expr isNestedAlt forceBreak = printTernaryGuarded GuardNone expr isNestedAlt forceBreak

printTernaryGuarded :: LeftGuard -> Expr -> Boolean -> Boolean -> Doc
printTernaryGuarded guard expr isNestedAlt forceBreak = case expr of
  EConditional test cons alt ->
    let
      testDoc =
        if exprPrec test < 1 then
          concat [ text "(", indent (printExpr test), text ")" ]
        else
          printExprGuarded guard test
      consDoc = case cons of
        EConditional _ _ _ ->
          concat
            [ ifBreak empty (text "(")
            , printTernary cons true
            , ifBreak empty (text ")")
            ]
        _ -> printExpr cons
      altDoc = case alt of
        EConditional _ _ _ -> printTernary alt true
        _ -> printExpr alt
      branches =
        concat
          [ line
          , text "? "
          , align 2 consDoc
          , line
          , text ": "
          , align 2 altDoc
          ]
    in
      if isNestedAlt then
        concat [ testDoc, branches ]
      else
        groupWith { id: Nothing, shouldBreak: forceBreak } $ concat [ testDoc, indent branches ]
  _ -> printExprGuarded guard expr

-- Binary / Logical expression chains
exprPrec :: Expr -> Int
exprPrec e = case e of
  ECommented _ _ inner -> exprPrec inner
  EAssign _ _ _ -> 0
  EConditional _ _ _ -> 0
  EArrow _ -> 0
  EAs _ _ -> 0
  ELogical "??" _ _ -> 1
  ELogical "||" _ _ -> 2
  ELogical "&&" _ _ -> 3
  EBinary "|" _ _ -> 4
  EBinary "^" _ _ -> 5
  EBinary "&" _ _ -> 6
  EBinary "==" _ _ -> 7
  EBinary "!=" _ _ -> 7
  EBinary "===" _ _ -> 7
  EBinary "!==" _ _ -> 7
  EBinary "<" _ _ -> 8
  EBinary "<=" _ _ -> 8
  EBinary ">" _ _ -> 8
  EBinary ">=" _ _ -> 8
  EBinary "in" _ _ -> 8
  EBinary "instanceof" _ _ -> 8
  EBinary "<<" _ _ -> 9
  EBinary ">>" _ _ -> 9
  EBinary ">>>" _ _ -> 9
  EBinary "+" _ _ -> 10
  EBinary "-" _ _ -> 10
  EBinary "*" _ _ -> 11
  EBinary "/" _ _ -> 11
  EBinary "%" _ _ -> 11
  EBinary "**" _ _ -> 12
  EUnary _ _ -> 13
  EAwait _ -> 13
  EUpdate _ true _ -> 13
  _ -> 15

opPrec :: String -> Int
opPrec op = case op of
  "??" -> 1
  "||" -> 2
  "&&" -> 3
  "|" -> 4
  "^" -> 5
  "&" -> 6
  "==" -> 7
  "!=" -> 7
  "===" -> 7
  "!==" -> 7
  "<" -> 8
  "<=" -> 8
  ">" -> 8
  ">=" -> 8
  "in" -> 8
  "instanceof" -> 8
  "<<" -> 9
  ">>" -> 9
  ">>>" -> 9
  "+" -> 10
  "-" -> 10
  "*" -> 11
  "/" -> 11
  "%" -> 11
  "**" -> 12
  _ -> 15

printSubExpr :: Int -> Expr -> Doc
printSubExpr minPrec e =
  if exprPrec e < minPrec then
    concat [ text "(", indent (printExpr e), text ")" ]
  else
    printExpr e

printCondTest :: Expr -> Doc
printCondTest expr = case expr of
  ELogical _ _ _ -> printBinaryChainUngroupedGuarded GuardNone expr
  _ -> printExpr expr

printBinaryChainGuarded :: LeftGuard -> Expr -> Doc
printBinaryChainGuarded guard root = group (printBinaryChainUngroupedGuarded guard root)

printBinaryChainUngroupedGuarded :: LeftGuard -> Expr -> Doc
printBinaryChainUngroupedGuarded initGuard root =
  let
    pRoot = exprPrec root
    parts = flattenBin initGuard pRoot root
  in
    concat parts
  where
  flattenBin :: LeftGuard -> Int -> Expr -> Array Doc
  flattenBin guard p e = case e of
    ELogical op l r | exprPrec e == p ->
      let
        leftParts = case l of
          ELogical opL _ _ | opL == op -> flattenBin guard p l
          _ ->
            let
              lNeedsParen = exprPrec l < p || isDifferentLogical op l
            in
              if lNeedsParen then [ concat [ text "(", indent (printExpr l), text ")" ] ]
              else [ printExprGuarded guard l ]
        rightParts = case r of
          ELogical opR _ _ | opR == op -> flattenBin GuardNone p r
          _ ->
            let
              rNeedsParen = exprPrec r < p || isDifferentLogical op r
            in
              if rNeedsParen then [ concat [ text "(", indent (printExpr r), text ")" ] ]
              else [ printExpr r ]
      in
        leftParts <> [ text (" " <> op), line ] <> rightParts
    EBinary op l r | exprPrec e == p ->
      let
        sameGroupLeft = case l of
          EBinary opL _ _ -> shouldFlatten op opL
          _ -> false
        leftNeedsClarityParen = case unwrapCommented l of
          EBinary opL _ _ ->
            ((isBitwiseOrShift opL || isBitwiseOrShift op) && opL /= op)
              || ((op == "+" || op == "-") && opL == "%")
          _ -> false
        leftNeedsExpParen = op == "**" && isUnaryAwaitOrUpdate l
        leftNeedsParen = exprPrec l <= p || leftNeedsClarityParen || leftNeedsExpParen
        leftParts =
          if sameGroupLeft then flattenBin guard p l
          else if leftNeedsParen then
            let innerGuard = if guard == GuardArrowBody then GuardArrowBody else GuardNone
            in [ concat [ text "(", indent (printExprGuarded innerGuard l), text ")" ] ]
          else [ printExprGuarded guard l ]
        rightNeedsClarityParen = case unwrapCommented r of
          EBinary opR _ _ ->
            ((isBitwiseOrShift opR || isBitwiseOrShift op) && opR /= op)
              || ((op == "+" || op == "-") && opR == "%")
          _ -> false
        rightNeedsExpParen = op == "**" && isAwaitExpr r
        rightNeedsParen = exprPrec r <= p || rightNeedsClarityParen || rightNeedsExpParen
        rightDoc = if rightNeedsParen then concat [ text "(", indent (printExpr r), text ")" ] else printExpr r
      in
        leftParts <> [ text (" " <> op), line, rightDoc ]
    _ -> [ printExprGuarded guard e ]

  isDifferentLogical :: String -> Expr -> Boolean
  isDifferentLogical parentOp child = case unwrapCommented child of
    ELogical opC _ _ -> opC /= parentOp
    _ -> false

  -- Prettier's `shouldFlatten(parentOp, nodeOp)`:
  -- Left-nested same-precedence binary ops flatten unless exponentiation (`**`),
  -- remainder (`%`), equality (`==`/`!=`/`===`/`!==`), bit-shifts (`<<`/`>>`/`>>>`),
  -- or mixed `*` and `/`.
  shouldFlatten :: String -> String -> Boolean
  shouldFlatten parentOp nodeOp
    | opPrec parentOp /= opPrec nodeOp = false
    | parentOp == "**" = false
    | parentOp == "%" || nodeOp == "%" = false
    | isEqualityOp parentOp = false
    | isShiftOp parentOp = false
    | (parentOp == "*" && nodeOp == "/") || (parentOp == "/" && nodeOp == "*") = false
    | otherwise = true

  isEqualityOp :: String -> Boolean
  isEqualityOp op = op == "==" || op == "!=" || op == "===" || op == "!=="

  isShiftOp :: String -> Boolean
  isShiftOp op = op == "<<" || op == ">>" || op == ">>>"

  isBitwiseOrShift :: String -> Boolean
  isBitwiseOrShift op =
    op == "|" || op == "^" || op == "&" || op == "<<" || op == ">>" || op == ">>>"

-- String Formatting (Prettier double-quote default, single-quote fallback minimizing escapes)
formatJsString :: String -> Char -> String
formatJsString rawInner origQuote =
  let
    counts = countQuotesInString rawInner
    targetQuote = if counts.double > counts.single then '\'' else '"'
    qStr = CU.singleton targetQuote
  in
    qStr <> reescapeForQuote rawInner origQuote targetQuote <> qStr

-- | Count total double and single quote characters in decoded string content
-- | (counting both unescaped quotes and escaped `\"` / `\'` while skipping `\\`).
countQuotesInString :: String -> { double :: Int, single :: Int }
countQuotesInString s = go 0 (CU.length s) 0 0
  where
  go i len dq sq
    | i >= len = { double: dq, single: sq }
    | otherwise =
        let c = charCodeAt s i
        in if c == 0x5C && i + 1 < len then
             let nc = charCodeAt s (i + 1)
             in if nc == 0x22 then go (i + 2) len (dq + 1) sq
                else if nc == 0x27 then go (i + 2) len dq (sq + 1)
                else go (i + 2) len dq sq
           else if c == 0x22 then go (i + 1) len (dq + 1) sq
           else if c == 0x27 then go (i + 1) len dq (sq + 1)
           else go (i + 1) len dq sq

reescapeForQuote :: String -> Char -> Char -> String
reescapeForQuote s origQ targetQ
  | origQ == targetQ = s
  | otherwise =
      let
        len = CU.length s
        origCode = toCharCode origQ
        targetCode = toCharCode targetQ
        targetStr = CU.singleton targetQ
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
                    void $ STArray.push (CU.singleton origQ) parts
                    go (i + 2)
                  else do
                    void $ STArray.push (CU.slice i (i + 2) s) parts
                    go (i + 2)
                else if c == targetCode then do
                  void $ STArray.push ("\\" <> targetStr) parts
                  go (i + 1)
                else do
                  void $ STArray.push (CU.slice i (i + 1) s) parts
                  go (i + 1)
          go 0
          frozen <- STArray.unsafeFreeze parts
          pure (joinStrings frozen)

joinStrings :: Array String -> String
joinStrings arr = case Array.uncons arr of
  Nothing -> ""
  Just { head, tail } -> Array.foldl (<>) head tail

charCodeAt :: String -> Int -> Int
charCodeAt s i = case CU.charAt i s of
  Just ch -> toCharCode ch
  Nothing -> -1
