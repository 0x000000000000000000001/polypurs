module Pandoc
  ( module Types
  , module Walk
  , module Filters
  , module Reader
  , module Writer
  , markdownToHtml
  , markdownToFilteredHtml
  ) where

import Prelude

import Pandoc.Filters (DocMetrics(..), annotateCodeBlocks, collectMetricsAndTransform, queryMetrics, rewriteLinks, runFilterPipeline, shiftHeaders) as Filters
import Pandoc.Reader.CommonMark (readCommonMark) as Reader
import Pandoc.Types (Alignment(..), Attr, Block(..), Caption, Cell, Citation, CitationMode(..), ColSpec, ColWidth(..), Format(..), Inline(..), ListAttributes, ListNumberDelim(..), ListNumberStyle(..), MathType(..), Meta(..), MetaValue(..), Pandoc(..), QuoteType(..), TableRow, TableBody, TableFoot, TableHead, Target, defaultListAttributes, emptyCaption, emptyMeta, nullAttr, stringifyBlocks, stringifyInline, stringifyInlines) as Types
import Pandoc.Walk (class Walkable, query, queryBlock, queryInline, walk, walkBlock, walkBlocks, walkInline, walkInlines) as Walk
import Pandoc.Writer.Html (writeHtml5String) as Writer

-- | Parse CommonMark + GFM to Pandoc AST and render directly to HTML5 (no filters).
markdownToHtml :: String -> String
markdownToHtml = Writer.writeHtml5String <<< Reader.readCommonMark

-- | Full pipeline: CommonMark -> Pandoc AST -> 4-pass generic AST filters -> HTML5.
markdownToFilteredHtml :: String -> String
markdownToFilteredHtml = Writer.writeHtml5String <<< Filters.runFilterPipeline <<< Reader.readCommonMark
