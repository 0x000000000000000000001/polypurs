module Pygments.Lexers.Json
  ( lexJson
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Partial.Unsafe (unsafePartial)
import Pygments.Engine (TokenSink, atEnd, emitTok, isHexDigit)
import Pygments.Token
  ( tidCommentMultiline
  , tidCommentSingle
  , tidError
  , tidKeywordConstant
  , tidNameTag
  , tidNumberFloat
  , tidNumberInteger
  , tidPunctuation
  , tidStringDouble
  , tidWhitespace
  )

type PendingQueue r =
  { tok :: STArray r Int
  , start :: STArray r Int
  , end :: STArray r Int
  , len :: STRef r Int
  , cap :: STRef r Int
  }

newQueue :: forall r. ST r (PendingQueue r)
newQueue = do
  tok <- STArray.new
  start <- STArray.new
  end <- STArray.new
  len <- STRef.new 0
  cap <- STRef.new 0
  pure { tok, start, end, len, cap }

pushQ :: forall r. PendingQueue r -> Int -> Int -> Int -> ST r Unit
pushQ q t s e = do
  l <- STRef.read q.len
  c <- STRef.read q.cap
  if l < c then do
    unsafePartial (STArrayP.poke l t q.tok)
    unsafePartial (STArrayP.poke l s q.start)
    unsafePartial (STArrayP.poke l e q.end)
    void (STRef.write (l + 1) q.len)
  else do
    _ <- STArray.push t q.tok
    _ <- STArray.push s q.start
    _ <- STArray.push e q.end
    _ <- STRef.write (l + 1) q.len
    void (STRef.write (c + 1) q.cap)

flushQueue :: forall r. TokenSink r -> PendingQueue r -> Boolean -> ST r Unit
flushQueue sink q replaceStrWithTag = do
  l <- STRef.read q.len
  if l > 0 then do
    ST.for 0 l \i -> do
      t <- unsafePartial (STArrayP.peek i q.tok)
      s <- unsafePartial (STArrayP.peek i q.start)
      e <- unsafePartial (STArrayP.peek i q.end)
      let outTok = if replaceStrWithTag && t == tidStringDouble then tidNameTag else t
      emitTok sink outTok s e
    void (STRef.write 0 q.len)
  else pure unit

-- | Exact Pygments 2.21.1 JsonLexer state machine over unboxed code-unit array.
lexJson :: forall r. TokenSink r -> ST r Unit
lexJson sink = do
  let codes = sink.codes
  let len = Array.length codes
  q <- newQueue
  posRef <- STRef.new 0
  ST.while ((\p -> p < len) <$> STRef.read posRef) do
    pos <- STRef.read posRef
    let c = unsafePartial (Array.unsafeIndex codes pos)
    if c == 0x22 then do -- '"'
      let closeIdx = scanJsonString codes (pos + 1) len
      if closeIdx >= 0 then do
        pushQ q tidStringDouble pos (closeIdx + 1)
        void (STRef.write (closeIdx + 1) posRef)
      else do
        flushQueue sink q false
        emitTok sink tidError pos len
        void (STRef.write len posRef)
    else if isJsonWs c then do
      let endPos = scanJsonWs codes (pos + 1) len
      ql <- STRef.read q.len
      if ql > 0 then pushQ q tidWhitespace pos endPos
      else emitTok sink tidWhitespace pos endPos
      void (STRef.write endPos posRef)
    else if c == 0x3A then do -- ':'
      flushQueue sink q true
      let endPos = scanJsonPunct codes (pos + 1) len
      emitTok sink tidPunctuation pos endPos
      void (STRef.write endPos posRef)
    else if isJsonPunct c then do
      flushQueue sink q false
      let endPos = scanJsonPunct codes (pos + 1) len
      emitTok sink tidPunctuation pos endPos
      void (STRef.write endPos posRef)
    else if isJsonInt c then do
      flushQueue sink q false
      let res = scanJsonNum codes (pos + 1) len
      let tokId = if res.isFloat then tidNumberFloat else tidNumberInteger
      emitTok sink tokId pos res.end
      void (STRef.write res.end posRef)
    else if c == 0x66 || c == 0x6E || c == 0x74 then do -- 'f', 'n', 't'
      flushQueue sink q false
      let endPos = scanJsonConst codes (pos + 1) len
      emitTok sink tidKeywordConstant pos endPos
      void (STRef.write endPos posRef)
    else if c == 0x2F then do -- '/'
      let c1 = atEnd codes (pos + 1) len
      if c1 == 0x2F then do -- '//'
        let endPos = scanUntilNl codes (pos + 2) len
        ql <- STRef.read q.len
        if ql > 0 then pushQ q tidCommentSingle pos endPos
        else emitTok sink tidCommentSingle pos endPos
        void (STRef.write endPos posRef)
      else if c1 == 0x2A then do -- '/*'
        let closeIdx = scanBlockComment codes (pos + 2) len
        if closeIdx >= 0 then do
          ql <- STRef.read q.len
          if ql > 0 then pushQ q tidCommentMultiline pos (closeIdx + 1)
          else emitTok sink tidCommentMultiline pos (closeIdx + 1)
          void (STRef.write (closeIdx + 1) posRef)
        else do
          flushQueue sink q false
          emitTok sink tidError pos len
          void (STRef.write len posRef)
      else do
        flushQueue sink q false
        emitTok sink tidError pos (pos + 1)
        void (STRef.write (pos + 1) posRef)
    else do
      flushQueue sink q false
      emitTok sink tidError pos (pos + 1)
      void (STRef.write (pos + 1) posRef)
  flushQueue sink q false

isJsonWs :: Int -> Boolean
isJsonWs c = c == 0x20 || c == 0x0A || c == 0x0D || c == 0x09

isJsonPunct :: Int -> Boolean
isJsonPunct c = c == 0x7B || c == 0x7D || c == 0x5B || c == 0x5D || c == 0x2C

isJsonInt :: Int -> Boolean
isJsonInt c = (c >= 0x30 && c <= 0x39) || c == 0x2D

isJsonFloat :: Int -> Boolean
isJsonFloat c = c == 0x2E || c == 0x65 || c == 0x45 || c == 0x2B

isJsonConst :: Int -> Boolean
isJsonConst c =
  c == 0x74 || c == 0x72 || c == 0x75 || c == 0x65
    || c == 0x66 || c == 0x61 || c == 0x6C || c == 0x73 || c == 0x6E

-- | Exact Pygments JsonLexer string scan (zero-alloc tight ST.while loop).
scanJsonString :: Array Int -> Int -> Int -> Int
scanJsonString codes start len = ST.run do
  iRef <- STRef.new start
  escRef <- STRef.new false
  uniRef <- STRef.new 0
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < len) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    uni <- STRef.read uniRef
    if uni > 0 then do
      if isHexDigit c then do
        let nextUni = uni - 1
        _ <- STRef.write nextUni uniRef
        if nextUni == 0 then void (STRef.write false escRef) else pure unit
      else do
        _ <- STRef.write 0 uniRef
        void (STRef.write false escRef)
      void (STRef.write (i + 1) iRef)
    else do
      esc <- STRef.read escRef
      if esc then do
        if c == 0x75 then void (STRef.write 4 uniRef)
        else void (STRef.write false escRef)
        void (STRef.write (i + 1) iRef)
      else if c == 0x5C then do
        _ <- STRef.write true escRef
        void (STRef.write (i + 1) iRef)
      else if c == 0x22 then do
        _ <- STRef.write i resRef
        void (STRef.write len iRef)
      else
        void (STRef.write (i + 1) iRef)
  STRef.read resRef

scanJsonWs :: Array Int -> Int -> Int -> Int
scanJsonWs codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isJsonWs (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanJsonPunct :: Array Int -> Int -> Int -> Int
scanJsonPunct codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isJsonPunct (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanJsonConst :: Array Int -> Int -> Int -> Int
scanJsonConst codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isJsonConst (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanJsonNum :: Array Int -> Int -> Int -> { end :: Int, isFloat :: Boolean }
scanJsonNum codes start len = ST.run do
  iRef <- STRef.new start
  flRef <- STRef.new false
  doneRef <- STRef.new false
  ST.while ((\d -> not d) <$> STRef.read doneRef) do
    i <- STRef.read iRef
    if i < len then do
      let c = unsafePartial (Array.unsafeIndex codes i)
      if isJsonInt c then
        void (STRef.write (i + 1) iRef)
      else if isJsonFloat c then do
        _ <- STRef.write true flRef
        void (STRef.write (i + 1) iRef)
      else
        void (STRef.write true doneRef)
    else
      void (STRef.write true doneRef)
  end <- STRef.read iRef
  isFloat <- STRef.read flRef
  pure { end, isFloat }

scanUntilNl :: Array Int -> Int -> Int -> Int
scanUntilNl codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && atEnd codes i len /= 0x0A) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanBlockComment :: Array Int -> Int -> Int -> Int
scanBlockComment codes start len = ST.run do
  iRef <- STRef.new start
  starRef <- STRef.new false
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < len) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 0x2A then do
      _ <- STRef.write true starRef
      void (STRef.write (i + 1) iRef)
    else do
      saw <- STRef.read starRef
      if saw && c == 0x2F then do
        _ <- STRef.write i resRef
        void (STRef.write len iRef)
      else do
        _ <- STRef.write false starRef
        void (STRef.write (i + 1) iRef)
  STRef.read resRef
