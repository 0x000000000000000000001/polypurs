module CMark
  ( module AST
  , module Render
  , parse
  , parseWith
  , renderBlocks
  ) where

import CMark.AST (Alignment(..), Block(..), Inline(..), LinkDef, ListData, ListType(..), Options, RefMap, commonmarkOptions, gfmOptions) as AST
import CMark.AST (Block, Options, commonmarkOptions)
import CMark.Blocks (parseBlocks)
import CMark.Blocks.Render (renderGfmHtml, renderHtml, renderHtmlWith) as Render
import CMark.Html (renderBlock)

parse :: String -> Block
parse = parseBlocks commonmarkOptions

parseWith :: Options -> String -> Block
parseWith = parseBlocks

renderBlocks :: Block -> String
renderBlocks = renderBlock
