module Prettier.Js.Parser
  ( parseJs
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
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
  , Span
  , Stmt(..)
  , StmtNode
  , SwitchCase
  , TyField
  , TyParam
  , TypeExpr(..)
  , VarDeclarator
  , VarKind(..)
  )
import Prettier.Js.Lexer (lexJs)
import Prettier.Js.Token (Comment, Token, TokenKind(..))

type PState =
  { tokens :: Array Token
  , comments :: Array Comment
  , pos :: Int
  , commentPos :: Int
  }

newtype Parser a = Parser (PState -> Either String (Tuple a PState))

runP :: forall a. Parser a -> PState -> Either String (Tuple a PState)
runP (Parser f) = f

instance functorParser :: Functor Parser where
  map f (Parser p) = Parser \st -> case p st of
    Left e -> Left e
    Right (Tuple a st') -> Right (Tuple (f a) st')

instance applyParser :: Apply Parser where
  apply (Parser pf) (Parser pa) = Parser \st -> case pf st of
    Left e -> Left e
    Right (Tuple f st1) -> case pa st1 of
      Left e -> Left e
      Right (Tuple a st2) -> Right (Tuple (f a) st2)

instance applicativeParser :: Applicative Parser where
  pure a = Parser \st -> Right (Tuple a st)

instance bindParser :: Bind Parser where
  bind (Parser pa) f = Parser \st -> case pa st of
    Left e -> Left e
    Right (Tuple a st1) -> runP (f a) st1

instance monadParser :: Monad Parser

failP :: forall a. String -> Parser a
failP msg = Parser \_ -> Left msg

getState :: Parser PState
getState = Parser \st -> Right (Tuple st st)

deferP :: forall a. (Unit -> Parser a) -> Parser a
deferP f = Parser \st -> runP (f unit) st

tryP :: forall a. Parser a -> Parser (Maybe a)
tryP p = do
  saved <- getState
  Parser \st -> case runP p st of
    Right (Tuple a st') -> Right (Tuple (Just a) st')
    Left _ -> Right (Tuple Nothing saved)

eofTok :: Token
eofTok =
  { kind: TkEof
  , start: 0
  , end: 0
  , startLine: 1
  , endLine: 1
  , hadNewlineBefore: false
  , blankLineBefore: false
  }

peek :: Parser Token
peek = Parser \st ->
  Right (Tuple (fromMaybe eofTok (Array.index st.tokens st.pos)) st)

peekAt :: Int -> Parser Token
peekAt offset = Parser \st ->
  Right (Tuple (fromMaybe eofTok (Array.index st.tokens (st.pos + offset))) st)

prevToken :: Parser Token
prevToken = Parser \st ->
  Right (Tuple (fromMaybe eofTok (Array.index st.tokens (st.pos - 1))) st)

bump :: Parser Token
bump = Parser \st ->
  let tok = fromMaybe eofTok (Array.index st.tokens st.pos)
  in Right (Tuple tok (st { pos = st.pos + 1 }))

matchKind :: TokenKind -> Parser Boolean
matchKind k = do
  t <- peek
  if t.kind == k then do
    _ <- bump
    pure true
  else pure false

expectKind :: TokenKind -> String -> Parser Token
expectKind k expected = do
  t <- peek
  if t.kind == k then bump
  else failP ("Expected " <> expected <> " at line " <> show t.startLine)

matchKeyword :: String -> Parser Boolean
matchKeyword kw = do
  t <- peek
  if t.kind == TkIdent kw then do
    _ <- bump
    pure true
  else pure false

expectKeyword :: String -> Parser Token
expectKeyword kw = do
  t <- peek
  if t.kind == TkIdent kw then bump
  else failP ("Expected keyword '" <> kw <> "' at line " <> show t.startLine)

expectIdent :: Parser String
expectIdent = do
  t <- peek
  case t.kind of
    TkIdent name -> do
      _ <- bump
      pure name
    _ -> failP ("Expected identifier at line " <> show t.startLine)

consumeSemi :: Parser Unit
consumeSemi = do
  hasSemi <- matchKind TkSemi
  if hasSemi then pure unit
  else do
    tNext <- peek
    tPrev <- prevToken
    if tNext.kind == TkRBrace || tNext.kind == TkEof || tNext.hadNewlineBefore || tNext.startLine > tPrev.endLine then
      pure unit
    else
      failP ("Expected ';' at line " <> show tNext.startLine)

wrapLeadingComments :: Array Comment -> Int -> Expr -> Expr
wrapLeadingComments leading startLine expr =
  if Array.length leading == 0 then expr
  else case expr of
    ECommented c sl inner ->
      ECommented (c { leading = leading <> c.leading }) sl inner
    _ ->
      ECommented { leading, trailing: [], dangling: [] } startLine expr

wrapTrailingComments :: Array Comment -> Int -> Expr -> Expr
wrapTrailingComments trailing startLine expr =
  if Array.length trailing == 0 then expr
  else case expr of
    ECommented c sl inner ->
      ECommented (c { trailing = c.trailing <> trailing }) sl inner
    _ ->
      ECommented { leading: [], trailing, dangling: [] } startLine expr

-- Comment cursor helpers
takeCommentsBefore :: Int -> Parser (Array Comment)
takeCommentsBefore limitStart = Parser \st ->
  let
    go acc idx = case Array.index st.comments idx of
      Just c | c.start < limitStart -> go (Array.snoc acc c) (idx + 1)
      _ -> Tuple acc idx
    Tuple collected nextIdx = go [] st.commentPos
  in
    Right (Tuple collected (st { commentPos = nextIdx }))

takeTrailingSameLine :: Int -> Int -> Parser (Array Comment)
takeTrailingSameLine lineNum nextTokStart = Parser \st ->
  let
    go acc idx = case Array.index st.comments idx of
      Just c | c.startLine == lineNum && c.start < nextTokStart ->
        go (Array.snoc acc c) (idx + 1)
      _ -> Tuple acc idx
    Tuple collected nextIdx = go [] st.commentPos
  in
    Right (Tuple collected (st { commentPos = nextIdx }))

takeAllRemainingComments :: Parser (Array Comment)
takeAllRemainingComments = Parser \st ->
  let
    rest = Array.drop st.commentPos st.comments
  in
    Right (Tuple rest (st { commentPos = Array.length st.comments }))

-- | Parse a JS/TS source string into an AST with attached comments.
parseJs :: String -> Either String Program
parseJs src = case lexJs src of
  Left err -> Left err
  Right lexed ->
    let
      initState =
        { tokens: lexed.tokens
        , comments: lexed.comments
        , pos: 0
        , commentPos: 0
        }
    in
      case runP parseProgram initState of
        Left err -> Left err
        Right (Tuple prog _) -> Right prog

parseProgram :: Parser Program
parseProgram = do
  stmts <- parseStmtList TkEof
  trailing <- takeAllRemainingComments
  pure { body: stmts, trailingComments: trailing }

parseStmtList :: TokenKind -> Parser (Array StmtNode)
parseStmtList stopKind = go []
  where
  go acc = do
    t <- peek
    if t.kind == stopKind || t.kind == TkEof then pure acc
    else if t.kind == TkSemi then do
      _ <- bump
      go acc
    else do
      node <- parseStmtNode
      go (Array.snoc acc node)

parseStmtNode :: Parser StmtNode
parseStmtNode = do
  t0 <- peek
  leading <- takeCommentsBefore t0.start
  stmt <- parseStmt
  tEnd <- prevToken
  tNext <- peek
  let nextLimit = if tNext.kind == TkEof then 2147483647 else tNext.start
  trailing <- takeTrailingSameLine tEnd.endLine nextLimit
  let
    span :: Span
    span =
      { start: t0.start
      , end: tEnd.end
      , startLine: t0.startLine
      , endLine: tEnd.endLine
      }
    comments :: Comments
    comments = { leading, trailing, dangling: [] }
    blankBefore = case Array.index leading 0 of
      Just c0 -> c0.hasBlankLineBefore
      Nothing -> t0.blankLineBefore
  pure { stmt, span, comments, blankLineBefore: blankBefore }

parseBlockBody :: Parser { stmts :: Array StmtNode, dangling :: Array Comment }
parseBlockBody = do
  _ <- expectKind TkLBrace "'{'"
  stmts <- parseStmtList TkRBrace
  tClose <- expectKind TkRBrace "'}'"
  dangling <- takeCommentsBefore tClose.start
  pure { stmts, dangling }

parseStmt :: Parser Stmt
parseStmt = deferP \_ -> do
  t <- peek
  case t.kind of
    TkSemi -> do
      _ <- bump
      pure SEmpty
    TkLBrace -> do
      blk <- parseBlockBody
      pure (SBlock blk.stmts blk.dangling)
    TkIdent "import" -> parseImport
    TkIdent "export" -> parseExport
    TkIdent "const" -> parseVarDeclStmt VarConst
    TkIdent "let" -> parseVarDeclStmt VarLet
    TkIdent "var" -> parseVarDeclStmt VarVar
    TkIdent "function" -> parseFuncDecl false
    TkIdent "async" -> do
      t1 <- peekAt 1
      if t1.kind == TkIdent "function" then do
        _ <- bump
        parseFuncDecl true
      else parseExprStmt
    TkIdent "interface" -> parseInterfaceDecl
    TkIdent "type" -> do
      t1 <- peekAt 1
      case t1.kind of
        TkIdent _ -> do
          mTy <- tryP parseTypeAliasDecl
          case mTy of
            Just s -> pure s
            Nothing -> parseExprStmt
        _ -> parseExprStmt
    TkIdent "class" -> parseClassDecl
    TkIdent "if" -> parseIfStmt
    TkIdent "for" -> parseForStmt
    TkIdent "while" -> parseWhileStmt
    TkIdent "switch" -> parseSwitchStmt
    TkIdent "try" -> parseTryStmt
    TkIdent "return" -> parseReturnStmt
    TkIdent "throw" -> parseThrowStmt
    TkIdent "break" -> do
      _ <- bump
      consumeSemi
      pure SBreak
    TkIdent "continue" -> do
      _ <- bump
      consumeSemi
      pure SContinue
    _ -> parseExprStmt

parseExprStmt :: Parser Stmt
parseExprStmt = deferP \_ -> do
  e <- parseExpr
  consumeSemi
  pure (SExpr e)

-- Imports
parseImport :: Parser Stmt
parseImport = do
  _ <- expectKeyword "import"
  isType <- do
    t0 <- peek
    t1 <- peekAt 1
    if t0.kind == TkIdent "type" && t1.kind /= TkIdent "from" && t1.kind /= TkComma then do
      _ <- bump
      pure true
    else pure false
  t <- peek
  case t.kind of
    TkString src _ -> do
      _ <- bump
      consumeSemi
      pure (SImport { isType, defaultName: Nothing, namespaceName: Nothing, named: [], source: src })
    TkStar -> do
      _ <- bump
      _ <- expectKeyword "as"
      ns <- expectIdent
      _ <- expectKeyword "from"
      src <- expectStringLit
      consumeSemi
      pure (SImport { isType, defaultName: Nothing, namespaceName: Just ns, named: [], source: src })
    TkLBrace -> do
      named <- parseImportNamed
      _ <- expectKeyword "from"
      src <- expectStringLit
      consumeSemi
      pure (SImport { isType, defaultName: Nothing, namespaceName: Nothing, named, source: src })
    TkIdent defName -> do
      _ <- bump
      hasComma <- matchKind TkComma
      if hasComma then do
        t2 <- peek
        case t2.kind of
          TkStar -> do
            _ <- bump
            _ <- expectKeyword "as"
            ns <- expectIdent
            _ <- expectKeyword "from"
            src <- expectStringLit
            consumeSemi
            pure (SImport { isType, defaultName: Just defName, namespaceName: Just ns, named: [], source: src })
          TkLBrace -> do
            named <- parseImportNamed
            _ <- expectKeyword "from"
            src <- expectStringLit
            consumeSemi
            pure (SImport { isType, defaultName: Just defName, namespaceName: Nothing, named, source: src })
          _ -> failP ("Expected '{' or '*' after ',' in import at line " <> show t2.startLine)
      else do
        _ <- expectKeyword "from"
        src <- expectStringLit
        consumeSemi
        pure (SImport { isType, defaultName: Just defName, namespaceName: Nothing, named: [], source: src })
    _ -> failP ("Invalid import declaration at line " <> show t.startLine)

parseImportNamed :: Parser (Array ImportSpec)
parseImportNamed = do
  _ <- expectKind TkLBrace "'{'"
  specs <- parseSepList TkRBrace parseImportSpec
  _ <- expectKind TkRBrace "'}'"
  pure specs

parseImportSpec :: Parser ImportSpec
parseImportSpec = do
  t0 <- peek
  t1 <- peekAt 1
  isType <-
    if t0.kind == TkIdent "type" && t1.kind /= TkIdent "as" && t1.kind /= TkComma && t1.kind /= TkRBrace then do
      _ <- bump
      pure true
    else pure false
  imported <- expectIdent
  hasAs <- matchKeyword "as"
  local <- if hasAs then map Just expectIdent else pure Nothing
  pure { imported, local, isType }

expectStringLit :: Parser String
expectStringLit = do
  t <- peek
  case t.kind of
    TkString s _ -> do
      _ <- bump
      pure s
    _ -> failP ("Expected string literal at line " <> show t.startLine)

-- Exports
parseExport :: Parser Stmt
parseExport = do
  _ <- expectKeyword "export"
  isDefault <- matchKeyword "default"
  if isDefault then do
    t <- peek
    case t.kind of
      TkIdent "function" -> do
        fn <- parseFuncDecl false
        pure (SExportDefaultDecl fn)
      TkIdent "async" -> do
        t1 <- peekAt 1
        if t1.kind == TkIdent "function" then do
          _ <- bump
          fn <- parseFuncDecl true
          pure (SExportDefaultDecl fn)
        else do
          e <- parseExpr
          consumeSemi
          pure (SExportDefaultExpr e)
      TkIdent "class" -> do
        cls <- parseClassDecl
        pure (SExportDefaultDecl cls)
      _ -> do
        e <- parseExpr
        consumeSemi
        pure (SExportDefaultExpr e)
  else do
    t <- peek
    case t.kind of
      TkIdent "type" -> do
        t1 <- peekAt 1
        if t1.kind == TkLBrace then do
          _ <- bump
          parseExportNamed true
        else do
          decl <- parseTypeAliasDecl
          pure (SExportDecl decl)
      TkLBrace -> parseExportNamed false
      TkIdent "const" -> map SExportDecl (parseVarDeclStmt VarConst)
      TkIdent "let" -> map SExportDecl (parseVarDeclStmt VarLet)
      TkIdent "var" -> map SExportDecl (parseVarDeclStmt VarVar)
      TkIdent "function" -> map SExportDecl (parseFuncDecl false)
      TkIdent "async" -> do
        _ <- bump
        map SExportDecl (parseFuncDecl true)
      TkIdent "interface" -> map SExportDecl parseInterfaceDecl
      TkIdent "class" -> map SExportDecl parseClassDecl
      _ -> failP ("Unsupported export statement at line " <> show t.startLine)

parseExportNamed :: Boolean -> Parser Stmt
parseExportNamed isType = do
  _ <- expectKind TkLBrace "'{'"
  specs <- parseSepList TkRBrace parseExportSpec
  _ <- expectKind TkRBrace "'}'"
  hasFrom <- matchKeyword "from"
  source <- if hasFrom then map Just expectStringLit else pure Nothing
  consumeSemi
  pure (SExportNamed { isType, specs, source })

parseExportSpec :: Parser ExportSpec
parseExportSpec = do
  local <- expectIdent
  hasAs <- matchKeyword "as"
  exported <- if hasAs then map Just expectIdent else pure Nothing
  pure { local, exported }

-- Variable declarations
parseVarDeclStmt :: VarKind -> Parser Stmt
parseVarDeclStmt kind = do
  _ <- bump
  decls <- parseVarDeclarators
  consumeSemi
  pure (SVarDecl { kind, decls })

parseVarDeclarators :: Parser (Array VarDeclarator)
parseVarDeclarators = do
  first <- parseVarDeclarator
  go [ first ]
  where
  go acc = do
    hasComma <- matchKind TkComma
    if hasComma then do
      next <- parseVarDeclarator
      go (Array.snoc acc next)
    else pure acc

parseVarDeclarator :: Parser VarDeclarator
parseVarDeclarator = deferP \_ -> do
  pat <- parsePattern
  hasEq <- matchKind TkAssign
  initExpr <- if hasEq then map Just parseAssignExpr else pure Nothing
  pure { pattern: pat, init: initExpr }

-- Patterns
parsePattern :: Parser Pattern
parsePattern = deferP \_ -> parseBasePattern

parseBasePattern :: Parser Pattern
parseBasePattern = deferP \_ -> do
  t <- peek
  case t.kind of
    TkLBrace -> do
      _ <- bump
      props <- parseSepList TkRBrace parseObjPatProp
      _ <- expectKind TkRBrace "'}'"
      ty <- parseOptionalTypeAnnotation
      pure (PatObject props ty)
    TkLBracket -> do
      _ <- bump
      res <- parseArrPatElems
      _ <- expectKind TkRBracket "']'"
      ty <- parseOptionalTypeAnnotation
      pure (PatArray res.elems res.rest ty)
    TkIdent name -> do
      _ <- bump
      ty <- parseOptionalTypeAnnotation
      pure (PatIdent name ty)
    _ -> failP ("Expected binding pattern at line " <> show t.startLine)

parseObjPatProp :: Parser ObjPatProp
parseObjPatProp = do
  isRest <- matchKind TkEllipsis
  if isRest then do
    name <- expectIdent
    pure (ObjPatRest name)
  else do
    key <- expectIdent
    hasColon <- matchKind TkColon
    mPat <- if hasColon then map Just parsePattern else pure Nothing
    hasEq <- matchKind TkAssign
    mDef <- if hasEq then map Just parseAssignExpr else pure Nothing
    pure (ObjPatKey key mPat mDef)

parseArrPatElems :: Parser { elems :: Array Pattern, rest :: Maybe String }
parseArrPatElems = go []
  where
  go acc = do
    t <- peek
    if t.kind == TkRBracket || t.kind == TkEof then
      pure { elems: acc, rest: Nothing }
    else if t.kind == TkEllipsis then do
      _ <- bump
      r <- expectIdent
      _ <- matchKind TkComma
      pure { elems: acc, rest: Just r }
    else do
      p <- parsePattern
      hasEq <- matchKind TkAssign
      p2 <- if hasEq then map (PatDefault p) parseAssignExpr else pure p
      hasComma <- matchKind TkComma
      if hasComma then go (Array.snoc acc p2)
      else pure { elems: Array.snoc acc p2, rest: Nothing }

-- Functions
parseTypeParams :: Parser (Array String)
parseTypeParams = do
  t <- peek
  if t.kind == TkLt then do
    _ <- bump
    params <- parseSepList TkGt parseTypeParamItem
    _ <- expectKind TkGt "'>'"
    pure params
  else pure []

parseTypeParamItem :: Parser String
parseTypeParamItem = do
  name <- expectIdent
  -- Optional `extends Type` or `= Default`
  hasExt <- matchKeyword "extends"
  extStr <- if hasExt then map (\ty -> " extends " <> renderTypeInline ty) parseTypeExpr else pure ""
  hasEq <- matchKind TkAssign
  defStr <- if hasEq then map (\ty -> " = " <> renderTypeInline ty) parseTypeExpr else pure ""
  pure (name <> extStr <> defStr)

renderTypeInline :: TypeExpr -> String
renderTypeInline ty = case ty of
  TyName n [] -> n
  TyName n args -> n <> "<" <> joinStr ", " (map renderTypeInline args) <> ">"
  TyArray inner -> renderTypeInline inner <> "[]"
  TyUnion ts -> joinStr " | " (map renderTypeInline ts)
  TyIntersection ts -> joinStr " & " (map renderTypeInline ts)
  TyLiteral s -> s
  TyParen inner -> "(" <> renderTypeInline inner <> ")"
  TyTuple ts -> "[" <> joinStr ", " (map renderTypeInline ts) <> "]"
  TyObject _ -> "{ ... }"
  TyFunc _ ret -> "() => " <> renderTypeInline ret
  where
  joinStr :: String -> Array String -> String
  joinStr sep xs = case Array.uncons xs of
    Nothing -> ""
    Just { head, tail } -> Array.foldl (\acc x -> acc <> sep <> x) head tail

parseParams :: Parser (Array Param)
parseParams = do
  _ <- expectKind TkLParen "'('"
  params <- parseSepList TkRParen parseParam
  _ <- expectKind TkRParen "')'"
  pure params

parseParam :: Parser Param
parseParam = do
  rest <- matchKind TkEllipsis
  pat0 <- parseBasePatternNoType
  optional <- matchKind TkQuestion
  ty <- parseOptionalTypeAnnotation
  let pat = attachTypeToPattern pat0 ty
  hasEq <- matchKind TkAssign
  defaultVal <- if hasEq then map Just parseAssignExpr else pure Nothing
  pure { pattern: pat, optional, rest, defaultVal }

parseBasePatternNoType :: Parser Pattern
parseBasePatternNoType = do
  t <- peek
  case t.kind of
    TkLBrace -> do
      _ <- bump
      props <- parseSepList TkRBrace parseObjPatProp
      _ <- expectKind TkRBrace "'}'"
      pure (PatObject props Nothing)
    TkLBracket -> do
      _ <- bump
      res <- parseArrPatElems
      _ <- expectKind TkRBracket "']'"
      pure (PatArray res.elems res.rest Nothing)
    TkIdent name -> do
      _ <- bump
      pure (PatIdent name Nothing)
    _ -> failP ("Expected parameter pattern at line " <> show t.startLine)

attachTypeToPattern :: Pattern -> Maybe TypeExpr -> Pattern
attachTypeToPattern pat ty = case pat of
  PatIdent n _ -> PatIdent n ty
  PatObject ps _ -> PatObject ps ty
  PatArray es r _ -> PatArray es r ty
  PatDefault inner d -> PatDefault (attachTypeToPattern inner ty) d

parseOptionalTypeAnnotation :: Parser (Maybe TypeExpr)
parseOptionalTypeAnnotation = do
  hasColon <- matchKind TkColon
  if hasColon then map Just parseTypeExpr else pure Nothing

parseFuncDecl :: Boolean -> Parser Stmt
parseFuncDecl isAsync = do
  _ <- expectKeyword "function"
  name <- expectIdent
  typeParams <- parseTypeParams
  params <- parseParams
  returnType <- parseOptionalTypeAnnotation
  blk <- parseBlockBody
  pure (SFuncDecl { async: isAsync, name, typeParams, params, returnType, body: blk.stmts, danglingComments: blk.dangling })

-- Interfaces, Type Aliases, Classes
parseInterfaceDecl :: Parser Stmt
parseInterfaceDecl = do
  _ <- expectKeyword "interface"
  name <- expectIdent
  typeParams <- parseTypeParams
  hasExt <- matchKeyword "extends"
  extends <- if hasExt then parseTypeListUntil TkLBrace else pure []
  _ <- expectKind TkLBrace "'{'"
  fields <- parseTypeFields
  _ <- expectKind TkRBrace "'}'"
  pure (SInterfaceDecl { name, typeParams, extends, fields })

parseTypeListUntil :: TokenKind -> Parser (Array TypeExpr)
parseTypeListUntil stopKind = do
  first <- parseTypeExpr
  go [ first ]
  where
  go acc = do
    t <- peek
    if t.kind == stopKind || t.kind == TkEof then pure acc
    else do
      hasComma <- matchKind TkComma
      if hasComma then do
        next <- parseTypeExpr
        go (Array.snoc acc next)
      else pure acc

parseTypeFields :: Parser (Array TyField)
parseTypeFields = go []
  where
  go acc = do
    t <- peek
    if t.kind == TkRBrace || t.kind == TkEof then pure acc
    else do
      readonly <- matchKeyword "readonly"
      name <- expectPropNameStr
      optional <- matchKind TkQuestion
      _ <- expectKind TkColon "':'"
      ty <- parseTypeExpr
      hasSemi <- matchKind TkSemi
      hasComma <- matchKind TkComma
      let acc' = Array.snoc acc { name, optional, readonly, ty }
      if hasSemi || hasComma then go acc'
      else do
        tNext <- peek
        tPrev <- prevToken
        if tNext.kind == TkRBrace || tNext.kind == TkEof || tNext.hadNewlineBefore || tNext.startLine > tPrev.endLine then
          go acc'
        else
          failP ("Expected ';' or ',' after type field at line " <> show tNext.startLine)

parseTypeAliasDecl :: Parser Stmt
parseTypeAliasDecl = do
  _ <- expectKeyword "type"
  name <- expectIdent
  typeParams <- parseTypeParams
  _ <- expectKind TkAssign "'='"
  ty <- parseTypeExpr
  consumeSemi
  pure (STypeAliasDecl { name, typeParams, ty })

parseClassDecl :: Parser Stmt
parseClassDecl = do
  _ <- expectKeyword "class"
  name <- expectIdent
  typeParams <- parseTypeParams
  hasExt <- matchKeyword "extends"
  superClass <- if hasExt then map Just expectIdent else pure Nothing
  _ <- expectKind TkLBrace "'{'"
  members <- parseClassMembers
  _ <- expectKind TkRBrace "'}'"
  pure (SClassDecl { name, typeParams, superClass, members })

parseClassMembers :: Parser (Array ClassMember)
parseClassMembers = go []
  where
  go acc = do
    t <- peek
    if t.kind == TkRBrace || t.kind == TkEof then pure acc
    else if t.kind == TkSemi then do
      _ <- bump
      go acc
    else do
      leading <- takeCommentsBefore t.start
      -- Optional visibility modifiers
      _ <- matchKeyword "public"
      _ <- matchKeyword "private"
      _ <- matchKeyword "protected"
      isStatic <- matchKeyword "static"
      isReadonly <- matchKeyword "readonly"
      isAsync <- do
        ta <- peek
        tb <- peekAt 1
        if ta.kind == TkIdent "async" && tb.kind /= TkLParen && tb.kind /= TkColon && tb.kind /= TkAssign && tb.kind /= TkSemi then do
          _ <- bump
          pure true
        else pure false
      name <- expectPropNameStr
      tNext <- peek
      member <-
        if tNext.kind == TkLParen || tNext.kind == TkLt then do
          tParams <- parseTypeParams
          params <- parseParams
          retTy <- parseOptionalTypeAnnotation
          blk <- parseBlockBody
          tEnd <- prevToken
          tAfter <- peek
          trailing <- takeTrailingSameLine tEnd.endLine (if tAfter.kind == TkEof then 2147483647 else tAfter.start)
          pure (ClassMethod { name, isStatic, async: isAsync, typeParams: tParams, params, returnType: retTy, body: blk.stmts, danglingComments: blk.dangling, comments: { leading, trailing, dangling: [] } })
        else do
          optional <- matchKind TkQuestion
          ty <- parseOptionalTypeAnnotation
          hasEq <- matchKind TkAssign
          initExpr <- if hasEq then map Just parseAssignExpr else pure Nothing
          consumeSemi
          tEnd <- prevToken
          tAfter <- peek
          trailing <- takeTrailingSameLine tEnd.endLine (if tAfter.kind == TkEof then 2147483647 else tAfter.start)
          pure (ClassField { name, isStatic, isReadonly, optional, ty, init: initExpr, comments: { leading, trailing, dangling: [] } })
      go (Array.snoc acc member)

-- Control Flow Statements
parseIfStmt :: Parser Stmt
parseIfStmt = do
  _ <- expectKeyword "if"
  _ <- expectKind TkLParen "'('"
  test <- parseExpr
  _ <- expectKind TkRParen "')'"
  consequent <- parseStmtNode
  hasElse <- matchKeyword "else"
  alternate <- if hasElse then map Just parseStmtNode else pure Nothing
  pure (SIf { test, consequent, alternate })

parseForStmt :: Parser Stmt
parseForStmt = do
  _ <- expectKeyword "for"
  _ <- expectKind TkLParen "'('"
  t <- peek
  -- Check for..of / for..in
  mForOf <- tryP do
    kind <- case t.kind of
      TkIdent "const" -> bump $> VarConst
      TkIdent "let" -> bump $> VarLet
      TkIdent "var" -> bump $> VarVar
      _ -> failP "not var"
    lhs <- parsePattern
    tOp <- peek
    isIn <- case tOp.kind of
      TkIdent "of" -> bump $> false
      TkIdent "in" -> bump $> true
      _ -> failP "not of/in"
    rhs <- parseExpr
    _ <- expectKind TkRParen "')'"
    pure { kind, lhs, rhs, isIn }
  case mForOf of
    Just r -> do
      body <- parseStmtNode
      pure (SForOf { kind: r.kind, lhs: r.lhs, rhs: r.rhs, isIn: r.isIn, body })
    Nothing -> do
      tInit <- peek
      initPart <- case tInit.kind of
        TkSemi -> pure Nothing
        TkIdent "const" -> do
          _ <- bump
          ds <- parseVarDeclarators
          pure (Just (ForInitVar VarConst ds))
        TkIdent "let" -> do
          _ <- bump
          ds <- parseVarDeclarators
          pure (Just (ForInitVar VarLet ds))
        TkIdent "var" -> do
          _ <- bump
          ds <- parseVarDeclarators
          pure (Just (ForInitVar VarVar ds))
        _ -> map (Just <<< ForInitExpr) parseExpr
      _ <- expectKind TkSemi "';'"
      tTest <- peek
      testPart <- if tTest.kind == TkSemi then pure Nothing else map Just parseExpr
      _ <- expectKind TkSemi "';'"
      tUpd <- peek
      updPart <- if tUpd.kind == TkRParen then pure Nothing else map Just parseExpr
      _ <- expectKind TkRParen "')'"
      body <- parseStmtNode
      pure (SFor { init: initPart, test: testPart, update: updPart, body })

parseWhileStmt :: Parser Stmt
parseWhileStmt = do
  _ <- expectKeyword "while"
  _ <- expectKind TkLParen "'('"
  test <- parseExpr
  _ <- expectKind TkRParen "')'"
  body <- parseStmtNode
  pure (SWhile { test, body })

parseSwitchStmt :: Parser Stmt
parseSwitchStmt = do
  _ <- expectKeyword "switch"
  _ <- expectKind TkLParen "'('"
  discriminant <- parseExpr
  _ <- expectKind TkRParen "')'"
  _ <- expectKind TkLBrace "'{'"
  cases <- parseSwitchCases
  tClose <- expectKind TkRBrace "'}'"
  dangling <- takeCommentsBefore tClose.start
  pure (SSwitch { discriminant, cases, danglingComments: dangling })

parseSwitchCases :: Parser (Array SwitchCase)
parseSwitchCases = go []
  where
  go acc = do
    t <- peek
    case t.kind of
      TkRBrace -> pure acc
      TkEof -> pure acc
      TkIdent "case" -> do
        _ <- bump
        test <- parseExpr
        _ <- expectKind TkColon "':'"
        stmts <- parseCaseBody
        go (Array.snoc acc { test: Just test, consequent: stmts })
      TkIdent "default" -> do
        _ <- bump
        _ <- expectKind TkColon "':'"
        stmts <- parseCaseBody
        go (Array.snoc acc { test: Nothing, consequent: stmts })
      _ -> failP ("Expected 'case' or 'default' in switch at line " <> show t.startLine)

parseCaseBody :: Parser (Array StmtNode)
parseCaseBody = go []
  where
  -- Using a boolean predicate avoids generating a multi-branch case join-point
  -- thunk returning `Parser a` (see COMPILER_BOTTLENECKS.md for the gopurs bug).
  isCaseBoundary :: TokenKind -> Boolean
  isCaseBoundary TkRBrace = true
  isCaseBoundary TkEof = true
  isCaseBoundary (TkIdent "case") = true
  isCaseBoundary (TkIdent "default") = true
  isCaseBoundary _ = false

  go acc = do
    t <- peek
    if isCaseBoundary t.kind then pure acc
    else if t.kind == TkSemi then do
      _ <- bump
      go acc
    else do
      n <- parseStmtNode
      go (Array.snoc acc n)

parseTryStmt :: Parser Stmt
parseTryStmt = do
  _ <- expectKeyword "try"
  tryBlk <- parseBlockBody
  hasCatch <- matchKeyword "catch"
  catchRes <-
    if hasCatch then do
      hasParen <- matchKind TkLParen
      param <-
        if hasParen then do
          p <- expectIdent
          _ <- parseOptionalTypeAnnotation
          _ <- expectKind TkRParen "')'"
          pure (Just p)
        else pure Nothing
      cBlk <- parseBlockBody
      pure { param, block: Just cBlk.stmts, dangling: cBlk.dangling }
    else pure { param: Nothing, block: Nothing, dangling: [] }
  hasFinally <- matchKeyword "finally"
  finRes <-
    if hasFinally then do
      fBlk <- parseBlockBody
      pure { block: Just fBlk.stmts, dangling: fBlk.dangling }
    else pure { block: Nothing, dangling: [] }
  pure (STry
    { block: tryBlk.stmts
    , blockDangling: tryBlk.dangling
    , catchParam: catchRes.param
    , catchBlock: catchRes.block
    , catchDangling: catchRes.dangling
    , finallyBlock: finRes.block
    , finallyDangling: finRes.dangling
    })

parseReturnStmt :: Parser Stmt
parseReturnStmt = do
  _ <- expectKeyword "return"
  t <- peek
  if t.kind == TkSemi then do
    _ <- bump
    pure (SReturn Nothing)
  else if t.kind == TkRBrace || t.kind == TkEof || t.hadNewlineBefore then
    pure (SReturn Nothing)
  else do
    e <- parseExpr
    consumeSemi
    pure (SReturn (Just e))

parseThrowStmt :: Parser Stmt
parseThrowStmt = do
  _ <- expectKeyword "throw"
  e <- parseExpr
  consumeSemi
  pure (SThrow e)

-- TypeScript Type Expressions
parseTypeExpr :: Parser TypeExpr
parseTypeExpr = deferP \_ -> do
  _ <- matchKind TkBitOr -- optional leading `|`
  first <- parseIntersectionType
  go [ first ]
  where
  go acc = do
    hasOr <- matchKind TkBitOr
    if hasOr then do
      next <- parseIntersectionType
      go (Array.snoc acc next)
    else pure case Array.length acc of
      1 -> fromMaybe (TyName "any" []) (Array.index acc 0)
      _ -> TyUnion acc

parseIntersectionType :: Parser TypeExpr
parseIntersectionType = do
  _ <- matchKind TkBitAnd -- optional leading `&`
  first <- parsePostfixType
  go [ first ]
  where
  go acc = do
    hasAnd <- matchKind TkBitAnd
    if hasAnd then do
      next <- parsePostfixType
      go (Array.snoc acc next)
    else pure case Array.length acc of
      1 -> fromMaybe (TyName "any" []) (Array.index acc 0)
      _ -> TyIntersection acc

parsePostfixType :: Parser TypeExpr
parsePostfixType = do
  base <- parsePrimaryType
  go base
  where
  go acc = do
    t0 <- peek
    t1 <- peekAt 1
    if t0.kind == TkLBracket && t1.kind == TkRBracket then do
      _ <- bump
      _ <- bump
      go (TyArray acc)
    else pure acc

parsePrimaryType :: Parser TypeExpr
parsePrimaryType = deferP \_ -> do
  t <- peek
  case t.kind of
    TkLBrace -> do
      _ <- bump
      fields <- parseTypeFields
      _ <- expectKind TkRBrace "'}'"
      pure (TyObject fields)
    TkLBracket -> do
      _ <- bump
      elems <- parseSepList TkRBracket parseTypeExpr
      _ <- expectKind TkRBracket "']'"
      pure (TyTuple elems)
    TkLParen -> do
      -- Try function type `(a: T, b?: U) => R` first
      mFn <- tryP do
        _ <- expectKind TkLParen "'('"
        params <- parseSepList TkRParen parseTyParam
        _ <- expectKind TkRParen "')'"
        _ <- expectKind TkArrow "'=>'"
        ret <- parseTypeExpr
        pure (TyFunc params ret)
      case mFn of
        Just fnTy -> pure fnTy
        Nothing -> do
          _ <- expectKind TkLParen "'('"
          inner <- parseTypeExpr
          _ <- expectKind TkRParen "')'"
          pure (TyParen inner)
    TkString s _ -> do
      _ <- bump
      pure (TyLiteral ("\"" <> s <> "\""))
    TkNumber n -> do
      _ <- bump
      pure (TyLiteral n)
    TkIdent "true" -> bump $> TyLiteral "true"
    TkIdent "false" -> bump $> TyLiteral "false"
    TkIdent "null" -> bump $> TyLiteral "null"
    TkIdent "typeof" -> do
      _ <- bump
      name <- expectIdent
      pure (TyName ("typeof " <> name) [])
    TkIdent "keyof" -> do
      _ <- bump
      inner <- parsePrimaryType
      pure (TyName ("keyof " <> renderTypeInline inner) [])
    TkIdent name -> do
      _ <- bump
      -- Optional qualified type `A.B`
      fullName <- parseQualifiedTypeName name
      tNext <- peek
      if tNext.kind == TkLt then do
        _ <- bump
        args <- parseSepList TkGt parseTypeExpr
        _ <- expectKind TkGt "'>'"
        pure (TyName fullName args)
      else pure (TyName fullName [])
    _ -> failP ("Expected type expression at line " <> show t.startLine)

parseQualifiedTypeName :: String -> Parser String
parseQualifiedTypeName acc = do
  hasDot <- matchKind TkDot
  if hasDot then do
    n <- expectIdent
    parseQualifiedTypeName (acc <> "." <> n)
  else pure acc

parseTyParam :: Parser TyParam
parseTyParam = do
  rest <- matchKind TkEllipsis
  name <- expectIdent
  optional <- matchKind TkQuestion
  _ <- expectKind TkColon "':'"
  ty <- parseTypeExpr
  pure { name, optional, rest, ty }

-- Expressions (Precedence Climbing + Arrow Function Speculation)
parseExpr :: Parser Expr
parseExpr = deferP \_ -> parseAssignExpr

parseAssignExpr :: Parser Expr
parseAssignExpr = deferP \_ -> do
  t0 <- peek
  leading <- takeCommentsBefore t0.start
  -- Speculate arrow function first: `async? <T>? (params): Ret? => body` or `async? ident => body`
  mArrow <- tryP parseArrowFunc
  expr <- case mArrow of
    Just arr -> pure arr
    Nothing -> do
      lhs <- parseConditionalExpr
      t <- peek
      case assignOpOf t.kind of
        Just op -> do
          opLeading <- takeCommentsBefore t.start
          _ <- bump
          rhs <- parseAssignExpr
          pure (EAssign op (wrapTrailingComments opLeading t.startLine lhs) rhs)
        Nothing -> pure lhs
  pure (wrapLeadingComments leading t0.startLine expr)

assignOpOf :: TokenKind -> Maybe String
assignOpOf k = case k of
  TkAssign -> Just "="
  TkPlusAssign -> Just "+="
  TkMinusAssign -> Just "-="
  TkStarAssign -> Just "*="
  TkSlashAssign -> Just "/="
  TkModAssign -> Just "%="
  TkNullishAssign -> Just "??="
  TkAndAssign -> Just "&&="
  TkOrAssign -> Just "||="
  _ -> Nothing

parseArrowFunc :: Parser Expr
parseArrowFunc = deferP \_ -> do
  t0 <- peek
  isAsync <-
    if t0.kind == TkIdent "async" then do
      t1 <- peekAt 1
      if t1.kind == TkLParen || t1.kind == TkLt || isIdentKind t1.kind then do
        _ <- bump
        pure true
      else pure false
    else pure false
  t1 <- peek
  case t1.kind of
    TkIdent name -> do
      t2 <- peekAt 1
      if t2.kind == TkArrow then do
        _ <- bump
        _ <- bump
        body <- parseArrowBody
        pure (EArrow
          { async: isAsync
          , typeParams: []
          , params: [ { pattern: PatIdent name Nothing, optional: false, rest: false, defaultVal: Nothing } ]
          , returnType: Nothing
          , body
          })
      else failP "not single-param arrow"
    _ -> do
      typeParams <- parseTypeParams
      params <- parseParams
      returnType <- parseOptionalTypeAnnotation
      _ <- expectKind TkArrow "'=>'"
      body <- parseArrowBody
      pure (EArrow { async: isAsync, typeParams, params, returnType, body })

isIdentKind :: TokenKind -> Boolean
isIdentKind (TkIdent _) = true
isIdentKind _ = false

parseArrowBody :: Parser ArrowBody
parseArrowBody = do
  t <- peek
  if t.kind == TkLBrace then do
    blk <- parseBlockBody
    pure (ArrowBlock blk.stmts blk.dangling)
  else map ArrowExpr parseAssignExpr

parseConditionalExpr :: Parser Expr
parseConditionalExpr = deferP \_ -> do
  test <- parseBinaryExpr 1
  tQ <- peek
  if tQ.kind == TkQuestion then do
    qLeading <- takeCommentsBefore tQ.start
    _ <- bump
    cons <- parseAssignExpr
    _ <- expectKind TkColon "':'"
    alt <- parseAssignExpr
    pure (EConditional (wrapTrailingComments qLeading tQ.startLine test) cons alt)
  else pure test

binOpInfo :: TokenKind -> Maybe { op :: String, prec :: Int, isLogical :: Boolean, rightAssoc :: Boolean }
binOpInfo k = case k of
  TkNullish -> Just { op: "??", prec: 1, isLogical: true, rightAssoc: false }
  TkOr -> Just { op: "||", prec: 2, isLogical: true, rightAssoc: false }
  TkAnd -> Just { op: "&&", prec: 3, isLogical: true, rightAssoc: false }
  TkBitOr -> Just { op: "|", prec: 4, isLogical: false, rightAssoc: false }
  TkBitXor -> Just { op: "^", prec: 5, isLogical: false, rightAssoc: false }
  TkBitAnd -> Just { op: "&", prec: 6, isLogical: false, rightAssoc: false }
  TkEq -> Just { op: "==", prec: 7, isLogical: false, rightAssoc: false }
  TkNeq -> Just { op: "!=", prec: 7, isLogical: false, rightAssoc: false }
  TkStrictEq -> Just { op: "===", prec: 7, isLogical: false, rightAssoc: false }
  TkStrictNeq -> Just { op: "!==", prec: 7, isLogical: false, rightAssoc: false }
  TkLt -> Just { op: "<", prec: 8, isLogical: false, rightAssoc: false }
  TkLte -> Just { op: "<=", prec: 8, isLogical: false, rightAssoc: false }
  TkGt -> Just { op: ">", prec: 8, isLogical: false, rightAssoc: false }
  TkGte -> Just { op: ">=", prec: 8, isLogical: false, rightAssoc: false }
  TkIdent "in" -> Just { op: "in", prec: 8, isLogical: false, rightAssoc: false }
  TkIdent "instanceof" -> Just { op: "instanceof", prec: 8, isLogical: false, rightAssoc: false }
  TkShl -> Just { op: "<<", prec: 9, isLogical: false, rightAssoc: false }
  TkShr -> Just { op: ">>", prec: 9, isLogical: false, rightAssoc: false }
  TkUShr -> Just { op: ">>>", prec: 9, isLogical: false, rightAssoc: false }
  TkPlus -> Just { op: "+", prec: 10, isLogical: false, rightAssoc: false }
  TkMinus -> Just { op: "-", prec: 10, isLogical: false, rightAssoc: false }
  TkStar -> Just { op: "*", prec: 11, isLogical: false, rightAssoc: false }
  TkSlash -> Just { op: "/", prec: 11, isLogical: false, rightAssoc: false }
  TkPercent -> Just { op: "%", prec: 11, isLogical: false, rightAssoc: false }
  TkStarStar -> Just { op: "**", prec: 12, isLogical: false, rightAssoc: true }
  _ -> Nothing

isUnaryOrAwaitExpr :: Expr -> Boolean
isUnaryOrAwaitExpr (EUnary _ _) = true
isUnaryOrAwaitExpr (EAwait _) = true
isUnaryOrAwaitExpr (ECommented _ _ inner) = isUnaryOrAwaitExpr inner
isUnaryOrAwaitExpr _ = false

parseBinaryExpr :: Int -> Parser Expr
parseBinaryExpr minPrec = do
  tStart <- peek
  lhs <- parseUnaryExpr
  go (tStart.kind /= TkLParen) lhs
  where
  go lhsUnparen acc = do
    t <- peek
    if t.kind == TkIdent "as" && minPrec <= 8 then do
      opLeading <- takeCommentsBefore t.start
      _ <- bump
      ty <- parseTypeExpr
      go false (EAs (wrapTrailingComments opLeading t.startLine acc) ty)
    else case binOpInfo t.kind of
      Just info | info.prec >= minPrec ->
        if info.op == "**" && lhsUnparen && isUnaryOrAwaitExpr acc then
          failP ("Unary operator used immediately before exponentiation expression at line " <> show t.startLine)
        else do
          opLeading <- takeCommentsBefore t.start
          _ <- bump
          let nextMin = if info.rightAssoc then info.prec else info.prec + 1
          rhs <- parseBinaryExpr nextMin
          let accWithCmt = wrapTrailingComments opLeading t.startLine acc
          let combined = if info.isLogical then ELogical info.op accWithCmt rhs else EBinary info.op accWithCmt rhs
          go false combined
      _ -> pure acc

parseUnaryExpr :: Parser Expr
parseUnaryExpr = deferP \_ -> do
  t <- peek
  leading <- takeCommentsBefore t.start
  expr <- case t.kind of
    TkBang -> bump *> map (EUnary "!") parseUnaryExpr
    TkMinus -> bump *> map (EUnary "-") parseUnaryExpr
    TkPlus -> bump *> map (EUnary "+") parseUnaryExpr
    TkBitNot -> bump *> map (EUnary "~") parseUnaryExpr
    TkPlusPlus -> bump *> map (EUpdate "++" true) parseUnaryExpr
    TkMinusMinus -> bump *> map (EUpdate "--" true) parseUnaryExpr
    TkIdent "typeof" -> bump *> map (EUnary "typeof") parseUnaryExpr
    TkIdent "void" -> bump *> map (EUnary "void") parseUnaryExpr
    TkIdent "delete" -> bump *> map (EUnary "delete") parseUnaryExpr
    TkIdent "await" -> bump *> map EAwait parseUnaryExpr
    TkIdent "new" -> parseNewExpr
    _ -> parsePostfixExpr
  pure (wrapLeadingComments leading t.startLine expr)

parseNewExpr :: Parser Expr
parseNewExpr = do
  _ <- expectKeyword "new"
  callee <- parseMemberChainNoCall
  typeArgs <- parseCallTypeArgs
  hasParen <- matchKind TkLParen
  args <-
    if hasParen then do
      as <- parseSepList TkRParen parseCallArg
      _ <- expectKind TkRParen "')'"
      pure as
    else pure []
  pure (ENew { callee, typeArgs, args })

parseMemberChainNoCall :: Parser Expr
parseMemberChainNoCall = deferP \_ -> do
  base <- parsePrimaryExpr
  go base
  where
  go acc = do
    t <- peek
    case t.kind of
      TkDot -> do
        _ <- bump
        prop <- expectIdent
        go (EMember { object: acc, property: prop, optional: false })
      TkLBracket -> do
        _ <- bump
        idx <- parseExpr
        _ <- expectKind TkRBracket "']'"
        go (EIndex { object: acc, index: idx, optional: false })
      _ -> pure acc

parsePostfixExpr :: Parser Expr
parsePostfixExpr = deferP \_ -> do
  base <- parsePrimaryExpr
  e <- parsePostfixLoop base
  t <- peek
  if not t.hadNewlineBefore then case t.kind of
    TkPlusPlus -> bump $> EUpdate "++" false e
    TkMinusMinus -> bump $> EUpdate "--" false e
    _ -> pure e
  else pure e

parsePostfixLoop :: Expr -> Parser Expr
parsePostfixLoop acc = do
  t <- peek
  case t.kind of
    TkDot -> do
      _ <- bump
      prop <- expectIdent
      parsePostfixLoop (EMember { object: acc, property: prop, optional: false })
    TkOptChain -> do
      _ <- bump
      t2 <- peek
      case t2.kind of
        TkLParen -> do
          _ <- bump
          args <- parseSepList TkRParen parseCallArg
          _ <- expectKind TkRParen "')'"
          parsePostfixLoop (ECall { callee: acc, typeArgs: [], args, optional: true })
        TkLBracket -> do
          _ <- bump
          idx <- parseExpr
          _ <- expectKind TkRBracket "']'"
          parsePostfixLoop (EIndex { object: acc, index: idx, optional: true })
        _ -> do
          prop <- expectIdent
          parsePostfixLoop (EMember { object: acc, property: prop, optional: true })
    TkLBracket -> do
      _ <- bump
      idx <- parseExpr
      _ <- expectKind TkRBracket "']'"
      parsePostfixLoop (EIndex { object: acc, index: idx, optional: false })
    TkLParen -> do
      _ <- bump
      args <- parseSepList TkRParen parseCallArg
      _ <- expectKind TkRParen "')'"
      parsePostfixLoop (ECall { callee: acc, typeArgs: [], args, optional: false })
    TkLt -> do
      -- Speculate generic call `fn<T, U>(args)`
      mGenCall <- tryP do
        _ <- expectKind TkLt "'<'"
        tArgs <- parseSepList TkGt parseTypeExpr
        _ <- expectKind TkGt "'>'"
        _ <- expectKind TkLParen "'('"
        args <- parseSepList TkRParen parseCallArg
        _ <- expectKind TkRParen "')'"
        pure (ECall { callee: acc, typeArgs: tArgs, args, optional: false })
      case mGenCall of
        Just callExpr -> parsePostfixLoop callExpr
        Nothing -> pure acc
    _ -> pure acc

parseCallTypeArgs :: Parser (Array TypeExpr)
parseCallTypeArgs = do
  mArgs <- tryP do
    _ <- expectKind TkLt "'<'"
    tArgs <- parseSepList TkGt parseTypeExpr
    _ <- expectKind TkGt "'>'"
    tNext <- peek
    if tNext.kind == TkLParen then pure tArgs else failP "not type args"
  pure (fromMaybe [] mArgs)

parseCallArg :: Parser Expr
parseCallArg = do
  isSpread <- matchKind TkEllipsis
  if isSpread then map ESpread parseAssignExpr else parseAssignExpr

parsePrimaryExpr :: Parser Expr
parsePrimaryExpr = deferP \_ -> do
  t <- peek
  case t.kind of
    TkNumber n -> bump $> ENum n
    TkString s q -> bump $> EStr s q
    TkTplNoSub s -> bump $> ETemplate [ s ] []
    TkTplHead s -> do
      _ <- bump
      parseTemplateRest [ s ] []
    TkIdent "true" -> bump $> EBool true
    TkIdent "false" -> bump $> EBool false
    TkIdent "null" -> bump $> ENull
    TkIdent "this" -> bump $> EThis
    TkIdent "function" -> parseFuncExpr false
    TkIdent "async" -> do
      t1 <- peekAt 1
      if t1.kind == TkIdent "function" then do
        _ <- bump
        parseFuncExpr true
      else do
        _ <- bump
        pure (EIdent "async")
    TkIdent name -> bump $> EIdent name
    TkLParen -> do
      _ <- bump
      inner <- parseExpr
      _ <- expectKind TkRParen "')'"
      pure inner
    TkLBracket -> parseArrayExpr
    TkLBrace -> parseObjectExpr
    _ -> failP ("Unexpected token in expression at line " <> show t.startLine)

parseTemplateRest :: Array String -> Array Expr -> Parser Expr
parseTemplateRest quasis exprs = do
  e <- parseExpr
  let exprs' = Array.snoc exprs e
  t <- peek
  case t.kind of
    TkTplTail s -> do
      _ <- bump
      pure (ETemplate (Array.snoc quasis s) exprs')
    TkTplMid s -> do
      _ <- bump
      parseTemplateRest (Array.snoc quasis s) exprs'
    _ -> failP ("Expected template continuation at line " <> show t.startLine)

parseFuncExpr :: Boolean -> Parser Expr
parseFuncExpr isAsync = do
  _ <- expectKeyword "function"
  t <- peek
  name <- case t.kind of
    TkIdent n -> bump $> Just n
    _ -> pure Nothing
  typeParams <- parseTypeParams
  params <- parseParams
  returnType <- parseOptionalTypeAnnotation
  blk <- parseBlockBody
  pure (EFunc { async: isAsync, name, typeParams, params, returnType, body: blk.stmts, danglingComments: blk.dangling })

parseArrayExpr :: Parser Expr
parseArrayExpr = do
  tOpen <- expectKind TkLBracket "'['"
  tFirst <- peek
  if tFirst.kind == TkRBracket then do
    dangling <- takeCommentsBefore tFirst.start
    _ <- bump
    pure (EArray { elements: [], multiline: false, danglingComments: dangling })
  else do
    let multiline = tFirst.startLine > tOpen.endLine
    elems <- parseArrayElems
    tClose <- expectKind TkRBracket "']'"
    dangling <- takeCommentsBefore tClose.start
    pure (EArray { elements: elems, multiline, danglingComments: dangling })

parseArrayElems :: Parser (Array ArrayElem)
parseArrayElems = go []
  where
  go acc = do
    t <- peek
    if t.kind == TkRBracket || t.kind == TkEof then pure acc
    else do
      leading <- takeCommentsBefore t.start
      expr <- parseCallArg
      hasComma <- matchKind TkComma
      tEnd <- prevToken
      tNext <- peek
      trailing <-
        if tNext.kind == TkEof || tNext.startLine > tEnd.endLine then do
          let nextLimit = if tNext.kind == TkEof then 2147483647 else tNext.start
          takeTrailingSameLine tEnd.endLine nextLimit
        else
          pure []
      let
        blankBefore = case Array.index leading 0 of
          Just c0 -> c0.hasBlankLineBefore
          Nothing -> t.blankLineBefore
        elem :: ArrayElem
        elem =
          { expr
          , comments: { leading, trailing, dangling: [] }
          , startLine: t.startLine
          , blankLineBefore: blankBefore
          }
        acc' = Array.snoc acc elem
      if hasComma then go acc'
      else pure acc'

parseObjectExpr :: Parser Expr
parseObjectExpr = do
  tOpen <- expectKind TkLBrace "'{'"
  tFirst <- peek
  if tFirst.kind == TkRBrace then do
    dangling <- takeCommentsBefore tFirst.start
    _ <- bump
    pure (EObject { properties: [], multiline: false, danglingComments: dangling })
  else do
    let multiline = tFirst.startLine > tOpen.endLine
    props <- parseObjPropList
    tClose <- expectKind TkRBrace "'}'"
    dangling <- takeCommentsBefore tClose.start
    pure (EObject { properties: props, multiline, danglingComments: dangling })

parseObjPropList :: Parser (Array ObjProp)
parseObjPropList = go []
  where
  go acc = do
    t <- peek
    if t.kind == TkRBrace || t.kind == TkEof then pure acc
    else do
      res <- parseObjProp
      let acc' = Array.snoc acc res.prop
      if res.hadComma then go acc'
      else do
        tNext <- peek
        if tNext.kind == TkRBrace then pure acc'
        else failP ("Expected ',' or '}' after object property at line " <> show tNext.startLine)

parseObjProp :: Parser { prop :: ObjProp, hadComma :: Boolean }
parseObjProp = do
  t0 <- peek
  leading <- takeCommentsBefore t0.start
  isSpread <- matchKind TkEllipsis
  if isSpread then do
    e <- parseAssignExpr
    hadComma <- matchKind TkComma
    tEnd <- prevToken
    tNext <- peek
    trailing <- takeTrailingSameLine tEnd.endLine (if tNext.kind == TkEof then 2147483647 else tNext.start)
    pure { prop: PropSpread { expr: e, comments: { leading, trailing, dangling: [] } }, hadComma }
  else do
    isAsync <- do
      ta <- peek
      tb <- peekAt 1
      if ta.kind == TkIdent "async" && tb.kind /= TkColon && tb.kind /= TkComma && tb.kind /= TkRBrace && tb.kind /= TkLParen then do
        _ <- bump
        pure true
      else pure false
    key <- parsePropKey
    tAfterKey <- peek
    case tAfterKey.kind of
      TkLParen -> do
        params <- parseParams
        retTy <- parseOptionalTypeAnnotation
        blk <- parseBlockBody
        hadComma <- matchKind TkComma
        tEnd <- prevToken
        tNext <- peek
        trailing <- takeTrailingSameLine tEnd.endLine (if tNext.kind == TkEof then 2147483647 else tNext.start)
        pure { prop: PropMethod { async: isAsync, key, typeParams: [], params, returnType: retTy, body: blk.stmts, danglingComments: blk.dangling, comments: { leading, trailing, dangling: [] } }, hadComma }
      TkLt -> do
        tParams <- parseTypeParams
        params <- parseParams
        retTy <- parseOptionalTypeAnnotation
        blk <- parseBlockBody
        hadComma <- matchKind TkComma
        tEnd <- prevToken
        tNext <- peek
        trailing <- takeTrailingSameLine tEnd.endLine (if tNext.kind == TkEof then 2147483647 else tNext.start)
        pure { prop: PropMethod { async: isAsync, key, typeParams: tParams, params, returnType: retTy, body: blk.stmts, danglingComments: blk.dangling, comments: { leading, trailing, dangling: [] } }, hadComma }
      TkColon -> do
        _ <- bump
        val <- parseAssignExpr
        hadComma <- matchKind TkComma
        tEnd <- prevToken
        tNext <- peek
        trailing <- takeTrailingSameLine tEnd.endLine (if tNext.kind == TkEof then 2147483647 else tNext.start)
        pure { prop: PropKV { key, value: val, shorthand: false, comments: { leading, trailing, dangling: [] } }, hadComma }
      _ -> case key of
        KeyIdent identName -> do
          hadComma <- matchKind TkComma
          tEnd <- prevToken
          tNext <- peek
          trailing <- takeTrailingSameLine tEnd.endLine (if tNext.kind == TkEof then 2147483647 else tNext.start)
          pure { prop: PropKV { key, value: EIdent identName, shorthand: true, comments: { leading, trailing, dangling: [] } }, hadComma }
        _ -> failP ("Expected ':' after object property key at line " <> show tAfterKey.startLine)

parsePropKey :: Parser PropKey
parsePropKey = do
  t <- peek
  case t.kind of
    TkIdent name -> bump $> KeyIdent name
    TkString s q -> bump $> KeyString s q
    TkNumber n -> bump $> KeyNumber n
    TkLBracket -> do
      _ <- bump
      e <- parseAssignExpr
      _ <- expectKind TkRBracket "']'"
      pure (KeyComputed e)
    _ -> failP ("Expected property name at line " <> show t.startLine)

expectPropNameStr :: Parser String
expectPropNameStr = do
  t <- peek
  case t.kind of
    TkIdent name -> bump $> name
    TkString s _ -> bump $> ("\"" <> s <> "\"")
    TkNumber n -> bump $> n
    _ -> failP ("Expected property name at line " <> show t.startLine)

-- Comma-separated list with optional trailing comma until `stopKind`.
parseSepList :: forall a. TokenKind -> Parser a -> Parser (Array a)
parseSepList stopKind elemParser = go []
  where
  go acc = do
    t <- peek
    if t.kind == stopKind || t.kind == TkEof then pure acc
    else do
      item <- elemParser
      let acc' = Array.snoc acc item
      hasComma <- matchKind TkComma
      if hasComma then go acc' else pure acc'
