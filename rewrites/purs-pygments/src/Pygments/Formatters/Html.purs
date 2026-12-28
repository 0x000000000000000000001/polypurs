module Pygments.Formatters.Html
  ( module HtmlOpts
  , formatHtml
  , formatHtmlDefault
  , escapeHtml
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.String as String
import Data.String.CodeUnits as CU
import Partial.Unsafe (unsafePartial)
import Pygments.Engine (HtmlOptions, defaultHtmlOptions) as HtmlOpts
import Pygments.Engine (HtmlTables, atEnd, buildHtmlTables, defaultHtmlTables, toCodeArray)
import Pygments.Token (Token, tidText, tidToken, tokToId)

-- | Format a token array to HTML matching Pygments 2.21.1 HtmlFormatter byte-for-byte.
formatHtml :: HtmlOpts.HtmlOptions -> Array Token -> String
formatHtml opts tokens = formatHtmlWithTables (buildHtmlTables opts) tokens

formatHtmlDefault :: Array Token -> String
formatHtmlDefault tokens = formatHtmlWithTables defaultHtmlTables tokens

formatHtmlWithTables :: HtmlTables -> Array Token -> String
formatHtmlWithTables tables tokens =
  let len = Array.length tokens
  in
    ST.run do
      out <- STArray.new
      when (tables.prefix /= "") (void (STArray.push tables.prefix out))
      openTok <- STRef.new (-1)
      ST.for 0 len \idx -> do
        let tok = unsafePartial (Array.unsafeIndex tokens idx)
        let val = tok.value
        let vlen = CU.length val
        when (vlen > 0) do
          let tid = tokToId tok.tokenType
          let cid = if tid == tidToken || tid == tidText then 0 else tid
          let codes = toCodeArray val
          if vlen == 1 && atEnd codes 0 vlen == 0x0A then do
            ot <- STRef.read openTok
            if ot > 0 then do
              _ <- STArray.push tables.closeNl out
              void (STRef.write (-1) openTok)
            else do
              _ <- STArray.push tables.lineSep out
              when (ot == 0) (void (STRef.write (-1) openTok))
          else do
            segStartRef <- STRef.new 0
            ST.for 0 vlen \i -> do
              let c = unsafePartial (Array.unsafeIndex codes i)
              when (c == 0x0A) do
                segStart <- STRef.read segStartRef
                ot <- STRef.read openTok
                if i > segStart then do
                  if ot < 0 then do
                    when (cid > 0) (void (STArray.push (unsafePartial (Array.unsafeIndex tables.openTable cid)) out))
                    pushEscaped val codes segStart i out
                    if cid > 0 then void (STArray.push tables.closeNl out)
                    else void (STArray.push tables.lineSep out)
                  else do
                    when (ot /= cid) do
                      if ot > 0 then
                        void (STArray.push (unsafePartial (Array.unsafeIndex tables.switchTable cid)) out)
                      else
                        void (STArray.push (unsafePartial (Array.unsafeIndex tables.openTable cid)) out)
                    pushEscaped val codes segStart i out
                    if cid > 0 then void (STArray.push tables.closeNl out)
                    else void (STArray.push tables.lineSep out)
                    void (STRef.write (-1) openTok)
                else do
                  if ot > 0 then do
                    _ <- STArray.push tables.closeNl out
                    void (STRef.write (-1) openTok)
                  else do
                    _ <- STArray.push tables.lineSep out
                    when (ot == 0) (void (STRef.write (-1) openTok))
                void (STRef.write (i + 1) segStartRef)
            segStart <- STRef.read segStartRef
            when (vlen > segStart) do
              ot <- STRef.read openTok
              if ot < 0 then do
                when (cid > 0) (void (STArray.push (unsafePartial (Array.unsafeIndex tables.openTable cid)) out))
                void (STRef.write cid openTok)
              else when (ot /= cid) do
                if ot > 0 then
                  void (STArray.push (unsafePartial (Array.unsafeIndex tables.switchTable cid)) out)
                else
                  void (STArray.push (unsafePartial (Array.unsafeIndex tables.openTable cid)) out)
                void (STRef.write cid openTok)
              pushEscaped val codes segStart vlen out
      ot <- STRef.read openTok
      if ot > 0 then
        void (STArray.push tables.closeNl out)
      else when (ot == 0) do
        void (STArray.push tables.lineSep out)
      when (tables.suffix /= "") (void (STArray.push tables.suffix out))
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

pushEscaped :: forall r. String -> Array Int -> Int -> Int -> STArray.STArray r String -> ST.ST r Unit
pushEscaped src codes start end out = do
  rsRef <- STRef.new start
  ST.for start end \i -> do
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 0x26 || c == 0x3C || c == 0x3E then do
      rs <- STRef.read rsRef
      when (i > rs) (void (STArray.push (CU.slice rs i src) out))
      let rep = if c == 0x26 then "&amp;" else if c == 0x3C then "&lt;" else "&gt;"
      _ <- STArray.push rep out
      void (STRef.write (i + 1) rsRef)
    else
      pure unit
  rs <- STRef.read rsRef
  when (end > rs) (void (STArray.push (CU.slice rs end src) out))

-- | Escape HTML element text content (&, <, >) matching Pygments 2.21.1 HtmlFormatter.
escapeHtml :: String -> String
escapeHtml s =
  let
    codes = toCodeArray s
    len = Array.length codes
  in
    ST.run do
      out <- STArray.new
      pushEscaped s codes 0 len out
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)
