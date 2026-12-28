module Prettier.Doc.Builders
  ( empty
  , text
  , concat
  , join
  , line
  , softline
  , hardline
  , hardlineWithoutBreakParent
  , literalline
  , literallineWithoutBreakParent
  , breakParent
  , trim
  , group
  , groupWith
  , groupBreak
  , conditionalGroup
  , conditionalGroupWith
  , indent
  , align
  , alignString
  , dedent
  , dedentToRoot
  , markAsRoot
  , addAlignmentToDoc
  , ifBreak
  , ifBreakId
  , indentIfBreak
  , fill
  , lineSuffix
  , lineSuffixBoundary
  , label
  ) where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Prettier.Doc.Types (Doc(..), GroupId)

empty :: Doc
empty = Empty

text :: String -> Doc
text "" = Empty
text s = Text s

concat :: Array Doc -> Doc
concat parts = case Array.length parts of
  0 -> Empty
  1 -> case Array.index parts 0 of
    Just d -> d
    Nothing -> Empty
  _ -> Concat parts

-- | Join an array of docs with a separator doc, matching Prettier's `join`.
join :: Doc -> Array Doc -> Doc
join sep docs =
  let
    n = Array.length docs
  in
    if n == 0 then Empty
    else if n == 1 then case Array.index docs 0 of
      Just d -> d
      Nothing -> Empty
    else Concat $ ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        when (i > 0) do
          void $ STArray.push sep out
        case Array.index docs i of
          Just d -> void $ STArray.push d out
          Nothing -> pure unit
      STArray.unsafeFreeze out

line :: Doc
line = Line

softline :: Doc
softline = Softline

hardline :: Doc
hardline = Hardline

hardlineWithoutBreakParent :: Doc
hardlineWithoutBreakParent = HardlineNoBreak

literalline :: Doc
literalline = LiteralLine

literallineWithoutBreakParent :: Doc
literallineWithoutBreakParent = LiteralLineNoBreak

breakParent :: Doc
breakParent = BreakParent

trim :: Doc
trim = Trim

group :: Doc -> Doc
group = Group Nothing false

groupBreak :: Doc -> Doc
groupBreak = Group Nothing true

groupWith :: { id :: Maybe GroupId, shouldBreak :: Boolean } -> Doc -> Doc
groupWith opts = Group opts.id opts.shouldBreak

conditionalGroup :: Array Doc -> Doc
conditionalGroup states = ConditionalGroup Nothing false states

conditionalGroupWith :: { id :: Maybe GroupId, shouldBreak :: Boolean } -> Array Doc -> Doc
conditionalGroupWith opts states = ConditionalGroup opts.id opts.shouldBreak states

indent :: Doc -> Doc
indent = Indent

align :: Int -> Doc -> Doc
align n d
  | n == 0 = d
  | n < 0 = Dedent d
  | otherwise = AlignSpaces n d

alignString :: String -> Doc -> Doc
alignString "" d = d
alignString s d = AlignString s d

dedent :: Doc -> Doc
dedent = Dedent

dedentToRoot :: Doc -> Doc
dedentToRoot = DedentToRoot

markAsRoot :: Doc -> Doc
markAsRoot = MarkAsRoot

-- | Match Prettier's `addAlignmentToDoc(doc, size, tabWidth)`.
addAlignmentToDoc :: Doc -> Int -> Int -> Doc
addAlignmentToDoc doc size tabWidth
  | size <= 0 || tabWidth <= 0 = doc
  | otherwise =
      let
        levels = size / tabWidth
        remSpaces = size `mod` tabWidth
        indented = applyIndents levels doc
        withRem = if remSpaces == 0 then indented else AlignSpaces remSpaces indented
      in
        DedentToRoot withRem
  where
  applyIndents :: Int -> Doc -> Doc
  applyIndents n acc =
    if n <= 0 then acc else applyIndents (n - 1) (Indent acc)

ifBreak :: Doc -> Doc -> Doc
ifBreak breakDoc flatDoc = IfBreak Nothing breakDoc flatDoc

ifBreakId :: GroupId -> Doc -> Doc -> Doc
ifBreakId gid breakDoc flatDoc = IfBreak (Just gid) breakDoc flatDoc

indentIfBreak :: GroupId -> Boolean -> Doc -> Doc
indentIfBreak gid negateFlag doc = IndentIfBreak gid negateFlag doc

fill :: Array Doc -> Doc
fill = Fill

lineSuffix :: Doc -> Doc
lineSuffix = LineSuffix

lineSuffixBoundary :: Doc
lineSuffixBoundary = LineSuffixBoundary

label :: String -> Doc -> Doc
label "" d = d
label lbl d = Label lbl d
