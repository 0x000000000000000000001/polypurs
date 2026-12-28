module Jinja.Lexer
  ( ExprTok(..)
  , TemplateTok(..)
  , lexTemplate
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Enum (toEnum)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String as String
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Partial.Unsafe (unsafePartial)

data ExprTok
  = ETIdent String
  | ETInt Int
  | ETFloat Number
  | ETString String
  | ETPlus
  | ETMinus
  | ETStar
  | ETSlash
  | ETFloorDiv
  | ETPercent
  | ETPow
  | ETTilde
  | ETEq
  | ETNe
  | ETLt
  | ETLe
  | ETGt
  | ETGe
  | ETAssign
  | ETPipe
  | ETDot
  | ETComma
  | ETColon
  | ETLParen
  | ETRParen
  | ETLBracket
  | ETRBracket
  | ETLBrace
  | ETRBrace

derive instance eqExprTok :: Eq ExprTok

data TemplateTok
  = TTText String
  | TTVar (Array ExprTok)
  | TTBlock (Array ExprTok)

type Scanner =
  { src :: String
  , cs :: Array Char
  , len :: Int
  }

-- | Normalize line endings (CRLF/CR -> LF) and strip one trailing newline
-- | (matching Jinja2 default keep_trailing_newline=False).
normalizeSource :: String -> String
normalizeSource raw =
  let
    norm =
      if hasCr raw then normalizeCr raw
      else raw
    nLen = CU.length norm
  in
    if nLen > 0 && CU.charAt (nLen - 1) norm == Just '\n' then
      CU.slice 0 (nLen - 1) norm
    else
      norm

hasCr :: String -> Boolean
hasCr s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    go i
      | i >= len = Done false
      | toCharCode (unsafePartial (Array.unsafeIndex cs i)) == 0x0D = Done true
      | otherwise = Loop (i + 1)
  in
    tailRec go 0

normalizeCr :: String -> String
normalizeCr s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      iRef <- STRef.new 0
      runRef <- STRef.new 0
      ST.while ((\i -> i < len) <$> STRef.read iRef) do
        i <- STRef.read iRef
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        if c == 0x0D then do
          rs <- STRef.read runRef
          when (i > rs) (void (STArray.push (CU.slice rs i s) out))
          _ <- STArray.push "\n" out
          let nextI = if i + 1 < len && toCharCode (unsafePartial (Array.unsafeIndex cs (i + 1))) == 0x0A then i + 2 else i + 1
          _ <- STRef.write nextI iRef
          void (STRef.write nextI runRef)
        else
          void (STRef.write (i + 1) iRef)
      rs <- STRef.read runRef
      when (len > rs) (void (STArray.push (CU.slice rs len s) out))
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

codeAt :: Scanner -> Int -> Int
codeAt sc i =
  if i >= 0 && i < sc.len then
    toCharCode (unsafePartial (Array.unsafeIndex sc.cs i))
  else
    -1

isWs :: Int -> Boolean
isWs c = c == 0x20 || c == 0x09 || c == 0x0A || c == 0x0D

trimLeftWs :: String -> String
trimLeftWs s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    start = tailRec go 0
    go i
      | i >= len = Done len
      | isWs (toCharCode (unsafePartial (Array.unsafeIndex cs i))) = Loop (i + 1)
      | otherwise = Done i
  in
    if start == 0 then s else CU.slice start len s

trimRightWs :: String -> String
trimRightWs s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    end = tailRec go (len - 1)
    go i
      | i < 0 = Done 0
      | isWs (toCharCode (unsafePartial (Array.unsafeIndex cs i))) = Loop (i - 1)
      | otherwise = Done (i + 1)
  in
    if end == len then s else CU.slice 0 end s

-- | Lex a Jinja2 template into template tokens, handling whitespace stripping
-- | (`{{-`, `-}}`, `{%-`, `-%}`, `{#-`, `-#}`), comments `{# ... #}`, and
-- | literal `{% raw %}...{% endraw %}` blocks.
lexTemplate :: String -> Either String (Array TemplateTok)
lexTemplate rawSrc =
  let
    src = normalizeSource rawSrc
    cs = CU.toCharArray src
    sc = { src, cs, len: Array.length cs }
  in
    ST.run do
      out <- STArray.new
      posRef <- STRef.new 0
      stripNextRef <- STRef.new false
      errRef <- STRef.new (Nothing :: Maybe String)
      ST.while
        ( do
            pos <- STRef.read posRef
            e <- STRef.read errRef
            pure (pos < sc.len && e == Nothing)
        )
        do
          pos <- STRef.read posRef
          let nextOpen = findNextTagOpen sc pos
          -- Emit preceding text chunk
          when (nextOpen > pos) do
            let rawText = CU.slice pos nextOpen sc.src
            stripLead <- STRef.read stripNextRef
            let txt = if stripLead then trimLeftWs rawText else rawText
            _ <- STRef.write false stripNextRef
            when (txt /= "") (void (STArray.push (TTText txt) out))
          if nextOpen >= sc.len then
            void (STRef.write sc.len posRef)
          else do
            let kind = codeAt sc (nextOpen + 1)
            let stripPrev = codeAt sc (nextOpen + 2) == 0x2D -- '-'
            when stripPrev (stripTrailingFromLastText out)
            let bodyStart = if stripPrev then nextOpen + 3 else nextOpen + 2
            if kind == 0x23 then do -- {# comment #}
              case findCommentClose sc bodyStart of
                Nothing -> void (STRef.write (Just "Unterminated comment tag '{#'") errRef)
                Just cl -> do
                  _ <- STRef.write cl.stripAfter stripNextRef
                  void (STRef.write cl.nextPos posRef)
            else if kind == 0x7B then do -- {{ expr }}
              case lexExprTag sc bodyStart 0x7D of
                Left err -> void (STRef.write (Just err) errRef)
                Right r -> do
                  _ <- STArray.push (TTVar r.toks) out
                  _ <- STRef.write r.stripAfter stripNextRef
                  void (STRef.write r.nextPos posRef)
            else do -- {% block %}
              case lexExprTag sc bodyStart 0x25 of
                Left err -> void (STRef.write (Just err) errRef)
                Right r ->
                  if isRawOpen r.toks then do
                    -- Scan literal text until matching {% endraw %}
                    case findEndRaw sc r.nextPos of
                      Nothing -> void (STRef.write (Just "Unterminated {% raw %} block") errRef)
                      Just er -> do
                        let rawBody = CU.slice r.nextPos er.rawEnd sc.src
                        let rawBody1 = if r.stripAfter then trimLeftWs rawBody else rawBody
                        let rawBody2 = if er.stripBefore then trimRightWs rawBody1 else rawBody1
                        when (rawBody2 /= "") (void (STArray.push (TTText rawBody2) out))
                        _ <- STRef.write er.stripAfter stripNextRef
                        void (STRef.write er.nextPos posRef)
                  else do
                    _ <- STArray.push (TTBlock r.toks) out
                    _ <- STRef.write r.stripAfter stripNextRef
                    void (STRef.write r.nextPos posRef)
      e <- STRef.read errRef
      case e of
        Just err -> pure (Left err)
        Nothing -> Right <$> STArray.unsafeFreeze out

stripTrailingFromLastText :: forall r. STArray.STArray r TemplateTok -> ST.ST r Unit
stripTrailingFromLastText out = do
  n <- STArray.length out
  when (n > 0) do
    mbLast <- STArray.peek (n - 1) out
    case mbLast of
      Just (TTText t) ->
        let trimmed = trimRightWs t
        in
          if trimmed == "" then void (STArray.pop out)
          else void (STArray.poke (n - 1) (TTText trimmed) out)
      _ -> pure unit

isRawOpen :: Array ExprTok -> Boolean
isRawOpen toks = Array.length toks == 1 && unsafePartial (Array.unsafeIndex toks 0) == ETIdent "raw"

isEndRawToks :: Array ExprTok -> Boolean
isEndRawToks toks = Array.length toks == 1 && unsafePartial (Array.unsafeIndex toks 0) == ETIdent "endraw"

findNextTagOpen :: Scanner -> Int -> Int
findNextTagOpen sc start = tailRec go start
  where
  go i
    | i + 1 >= sc.len = Done sc.len
    | codeAt sc i == 0x7B =
        let c1 = codeAt sc (i + 1)
        in if c1 == 0x7B || c1 == 0x25 || c1 == 0x23 then Done i else Loop (i + 1)
    | otherwise = Loop (i + 1)

findCommentClose :: Scanner -> Int -> Maybe { nextPos :: Int, stripAfter :: Boolean }
findCommentClose sc start = tailRec go start
  where
  go i
    | i + 1 >= sc.len = Done Nothing
    | codeAt sc i == 0x2D && i + 2 < sc.len && codeAt sc (i + 1) == 0x23 && codeAt sc (i + 2) == 0x7D =
        Done (Just { nextPos: i + 3, stripAfter: true })
    | codeAt sc i == 0x23 && codeAt sc (i + 1) == 0x7D =
        Done (Just { nextPos: i + 2, stripAfter: false })
    | otherwise = Loop (i + 1)

findEndRaw :: Scanner -> Int -> Maybe { rawEnd :: Int, nextPos :: Int, stripBefore :: Boolean, stripAfter :: Boolean }
findEndRaw sc start = tailRec go start
  where
  go i
    | i + 1 >= sc.len = Done Nothing
    | codeAt sc i == 0x7B && codeAt sc (i + 1) == 0x25 =
        let
          stripBefore = codeAt sc (i + 2) == 0x2D
          bodyStart = if stripBefore then i + 3 else i + 2
        in
          case lexExprTag sc bodyStart 0x25 of
            Right r | isEndRawToks r.toks ->
              Done (Just { rawEnd: i, nextPos: r.nextPos, stripBefore, stripAfter: r.stripAfter })
            _ -> Loop (i + 2)
    | otherwise = Loop (i + 1)

-- | Lex expressions inside `{{ ... }}` (closeChar = 0x7D '}') or `{% ... %}` (closeChar = 0x25 '%').
lexExprTag :: Scanner -> Int -> Int -> Either String { toks :: Array ExprTok, nextPos :: Int, stripAfter :: Boolean }
lexExprTag sc start closeChar =
  ST.run do
    toks <- STArray.new
    iRef <- STRef.new start
    errRef <- STRef.new (Nothing :: Maybe String)
    doneRef <- STRef.new false
    stripRef <- STRef.new false
    ST.while
      ( do
          i <- STRef.read iRef
          d <- STRef.read doneRef
          e <- STRef.read errRef
          pure (i < sc.len && not d && e == Nothing)
      )
      do
        i0 <- STRef.read iRef
        let i = skipExprWs sc i0
        if i >= sc.len then
          void (STRef.write (Just "Unterminated Jinja tag") errRef)
        else do
          let c = codeAt sc i
          -- Check closing delimiter: -closeChar} or closeChar}
          if c == 0x2D && i + 2 < sc.len && codeAt sc (i + 1) == closeChar && codeAt sc (i + 2) == 0x7D then do
            _ <- STRef.write true stripRef
            _ <- STRef.write (i + 3) iRef
            void (STRef.write true doneRef)
          else if c == closeChar && i + 1 < sc.len && codeAt sc (i + 1) == 0x7D then do
            _ <- STRef.write false stripRef
            _ <- STRef.write (i + 2) iRef
            void (STRef.write true doneRef)
          else if c == 0x27 || c == 0x22 then do
            case lexStringLit sc i c of
              Left err -> void (STRef.write (Just err) errRef)
              Right r -> do
                _ <- STArray.push (ETString r.str) toks
                void (STRef.write r.nextPos iRef)
          else if c >= 0x30 && c <= 0x39 then do
            case lexNumberLit sc i of
              Left err -> void (STRef.write (Just err) errRef)
              Right r -> do
                _ <- STArray.push r.tok toks
                void (STRef.write r.nextPos iRef)
          else if isIdentStart c then do
            let end = scanIdent sc (i + 1)
            _ <- STArray.push (ETIdent (CU.slice i end sc.src)) toks
            void (STRef.write end iRef)
          else
            lexOperator sc i toks iRef errRef
    e <- STRef.read errRef
    d <- STRef.read doneRef
    pos <- STRef.read iRef
    sa <- STRef.read stripRef
    case e of
      Just err -> pure (Left err)
      Nothing ->
        if not d then pure (Left "Unterminated Jinja tag")
        else do
          arr <- STArray.unsafeFreeze toks
          pure (Right { toks: arr, nextPos: pos, stripAfter: sa })

skipExprWs :: Scanner -> Int -> Int
skipExprWs sc start = tailRec go start
  where
  go i
    | i >= sc.len = Done i
    | isWs (codeAt sc i) = Loop (i + 1)
    | otherwise = Done i

isIdentStart :: Int -> Boolean
isIdentStart c = (c >= 0x41 && c <= 0x5A) || (c >= 0x61 && c <= 0x7A) || c == 0x5F

isIdentCont :: Int -> Boolean
isIdentCont c = isIdentStart c || (c >= 0x30 && c <= 0x39)

scanIdent :: Scanner -> Int -> Int
scanIdent sc start = tailRec go start
  where
  go i
    | i >= sc.len = Done i
    | isIdentCont (codeAt sc i) = Loop (i + 1)
    | otherwise = Done i

lexOperator
  :: forall r
   . Scanner
  -> Int
  -> STArray.STArray r ExprTok
  -> STRef.STRef r Int
  -> STRef.STRef r (Maybe String)
  -> ST.ST r Unit
lexOperator sc i toks iRef errRef = do
  let c = codeAt sc i
  let c1 = codeAt sc (i + 1)
  case c of
    0x2B -> emit toks iRef ETPlus (i + 1)
    0x2D -> emit toks iRef ETMinus (i + 1)
    0x7E -> emit toks iRef ETTilde (i + 1)
    0x25 -> emit toks iRef ETPercent (i + 1)
    0x7C -> emit toks iRef ETPipe (i + 1)
    0x2E -> emit toks iRef ETDot (i + 1)
    0x2C -> emit toks iRef ETComma (i + 1)
    0x3A -> emit toks iRef ETColon (i + 1)
    0x28 -> emit toks iRef ETLParen (i + 1)
    0x29 -> emit toks iRef ETRParen (i + 1)
    0x5B -> emit toks iRef ETLBracket (i + 1)
    0x5D -> emit toks iRef ETRBracket (i + 1)
    0x7B -> emit toks iRef ETLBrace (i + 1)
    0x7D -> emit toks iRef ETRBrace (i + 1)
    0x2A ->
      if c1 == 0x2A then emit toks iRef ETPow (i + 2)
      else emit toks iRef ETStar (i + 1)
    0x2F ->
      if c1 == 0x2F then emit toks iRef ETFloorDiv (i + 2)
      else emit toks iRef ETSlash (i + 1)
    0x3D ->
      if c1 == 0x3D then emit toks iRef ETEq (i + 2)
      else emit toks iRef ETAssign (i + 1)
    0x21 ->
      if c1 == 0x3D then emit toks iRef ETNe (i + 2)
      else void (STRef.write (Just ("Unexpected '!' at offset " <> show i)) errRef)
    0x3C ->
      if c1 == 0x3D then emit toks iRef ETLe (i + 2)
      else emit toks iRef ETLt (i + 1)
    0x3E ->
      if c1 == 0x3D then emit toks iRef ETGe (i + 2)
      else emit toks iRef ETGt (i + 1)
    _ ->
      void (STRef.write (Just ("Unexpected character in Jinja expression at offset " <> show i)) errRef)
  where
  emit arr ref tok nextI = do
    _ <- STArray.push tok arr
    void (STRef.write nextI ref)

lexStringLit :: Scanner -> Int -> Int -> Either String { str :: String, nextPos :: Int }
lexStringLit sc start quoteCode =
  ST.run do
    out <- STArray.new
    iRef <- STRef.new (start + 1)
    runRef <- STRef.new (start + 1)
    doneRef <- STRef.new false
    errRef <- STRef.new (Nothing :: Maybe String)
    ST.while
      ( do
          i <- STRef.read iRef
          d <- STRef.read doneRef
          e <- STRef.read errRef
          pure (i < sc.len && not d && e == Nothing)
      )
      do
        i <- STRef.read iRef
        let c = codeAt sc i
        if c == quoteCode then do
          rs <- STRef.read runRef
          when (i > rs) (void (STArray.push (CU.slice rs i sc.src) out))
          _ <- STRef.write (i + 1) iRef
          void (STRef.write true doneRef)
        else if c == 0x5C then do
          rs <- STRef.read runRef
          when (i > rs) (void (STArray.push (CU.slice rs i sc.src) out))
          if i + 1 >= sc.len then
            void (STRef.write (Just "Unterminated escape in string literal") errRef)
          else do
            let esc = codeAt sc (i + 1)
            case esc of
              0x6E -> pushEsc out iRef runRef "\n" (i + 2)
              0x72 -> pushEsc out iRef runRef "\r" (i + 2)
              0x74 -> pushEsc out iRef runRef "\t" (i + 2)
              0x62 -> pushEsc out iRef runRef "\x08" (i + 2)
              0x66 -> pushEsc out iRef runRef "\x0C" (i + 2)
              0x5C -> pushEsc out iRef runRef "\\" (i + 2)
              0x27 -> pushEsc out iRef runRef "'" (i + 2)
              0x22 -> pushEsc out iRef runRef "\"" (i + 2)
              0x78 -> case parseHex sc (i + 2) 2 of
                Just n -> pushEsc out iRef runRef (cpStr n) (i + 4)
                Nothing -> pushEsc out iRef runRef "\\x" (i + 2)
              0x75 -> case parseHex sc (i + 2) 4 of
                Just n -> pushEsc out iRef runRef (cpStr n) (i + 6)
                Nothing -> pushEsc out iRef runRef "\\u" (i + 2)
              _ -> pushEsc out iRef runRef (CU.slice i (i + 2) sc.src) (i + 2)
        else
          void (STRef.write (i + 1) iRef)
    e <- STRef.read errRef
    d <- STRef.read doneRef
    pos <- STRef.read iRef
    case e of
      Just err -> pure (Left err)
      Nothing ->
        if not d then pure (Left "Unterminated string literal")
        else do
          parts <- STArray.unsafeFreeze out
          pure (Right { str: String.joinWith "" parts, nextPos: pos })
  where
  pushEsc :: forall r. STArray.STArray r String -> STRef.STRef r Int -> STRef.STRef r Int -> String -> Int -> ST.ST r Unit
  pushEsc arr iRef runRef s nextI = do
    _ <- STArray.push s arr
    _ <- STRef.write nextI iRef
    void (STRef.write nextI runRef)

lexNumberLit :: Scanner -> Int -> Either String { tok :: ExprTok, nextPos :: Int }
lexNumberLit sc start =
  let
    i1 = scanDigits sc start
    hasDot = i1 < sc.len && codeAt sc i1 == 0x2E && (i1 + 1 < sc.len && isDigit (codeAt sc (i1 + 1)))
    i2 = if hasDot then scanDigits sc (i1 + 1) else i1
    hasExp = i2 < sc.len && (codeAt sc i2 == 0x65 || codeAt sc i2 == 0x45)
    i3 =
      if not hasExp then i2
      else
        let
          e0 = i2 + 1
          e1 = if e0 < sc.len && (codeAt sc e0 == 0x2B || codeAt sc e0 == 0x2D) then e0 + 1 else e0
        in
          scanDigits sc e1
    raw = CU.slice start i3 sc.src
  in
    if hasDot || hasExp then
      case Number.fromString raw of
        Just f -> Right { tok: ETFloat f, nextPos: i3 }
        Nothing -> Left ("Invalid float literal: " <> raw)
    else
      case Int.fromString raw of
        Just n -> Right { tok: ETInt n, nextPos: i3 }
        Nothing -> case Number.fromString raw of
          Just f -> Right { tok: ETFloat f, nextPos: i3 }
          Nothing -> Left ("Invalid int literal: " <> raw)

isDigit :: Int -> Boolean
isDigit c = c >= 0x30 && c <= 0x39

scanDigits :: Scanner -> Int -> Int
scanDigits sc start = tailRec go start
  where
  go i
    | i >= sc.len = Done i
    | isDigit (codeAt sc i) = Loop (i + 1)
    | otherwise = Done i

parseHex :: Scanner -> Int -> Int -> Maybe Int
parseHex sc start count =
  if start + count > sc.len then Nothing
  else tailRec go { k: 0, acc: 0 }
  where
  go { k, acc }
    | k >= count = Done (Just acc)
    | otherwise =
        let c = codeAt sc (start + k)
        in
          if c >= 0x30 && c <= 0x39 then Loop { k: k + 1, acc: acc * 16 + (c - 0x30) }
          else if c >= 0x61 && c <= 0x66 then Loop { k: k + 1, acc: acc * 16 + (c - 0x61 + 10) }
          else if c >= 0x41 && c <= 0x46 then Loop { k: k + 1, acc: acc * 16 + (c - 0x41 + 10) }
          else Done Nothing

cpStr :: Int -> String
cpStr n = case toEnum n of
  Just cp -> CP.singleton cp
  Nothing -> ""
