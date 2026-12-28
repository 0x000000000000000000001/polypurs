module Pandoc.Types
  ( Pandoc(..)
  , Meta(..)
  , MetaValue(..)
  , Attr
  , nullAttr
  , Target
  , Format(..)
  , ListNumberStyle(..)
  , ListNumberDelim(..)
  , ListAttributes
  , defaultListAttributes
  , QuoteType(..)
  , MathType(..)
  , Alignment(..)
  , ColWidth(..)
  , ColSpec
  , Caption
  , emptyCaption
  , Cell
  , TableRow
  , TableHead
  , TableBody
  , TableFoot
  , CitationMode(..)
  , Citation
  , Block(..)
  , Inline(..)
  , emptyMeta
  , stringifyInlines
  , stringifyInline
  , stringifyBlocks
  ) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Partial.Unsafe (unsafePartial)

type Attr =
  { id :: String
  , classes :: Array String
  , kvs :: Array (Tuple String String)
  }

nullAttr :: Attr
nullAttr =
  { id: ""
  , classes: []
  , kvs: []
  }

type Target =
  { url :: String
  , title :: String
  }

newtype Format = Format String

derive instance eqFormat :: Eq Format
derive instance ordFormat :: Ord Format

instance showFormat :: Show Format where
  show (Format s) = "(Format " <> show s <> ")"

data ListNumberStyle
  = DefaultStyle
  | Example
  | Decimal
  | LowerRoman
  | UpperRoman
  | LowerAlpha
  | UpperAlpha

derive instance eqListNumberStyle :: Eq ListNumberStyle

instance showListNumberStyle :: Show ListNumberStyle where
  show = case _ of
    DefaultStyle -> "DefaultStyle"
    Example -> "Example"
    Decimal -> "Decimal"
    LowerRoman -> "LowerRoman"
    UpperRoman -> "UpperRoman"
    LowerAlpha -> "LowerAlpha"
    UpperAlpha -> "UpperAlpha"

data ListNumberDelim
  = DefaultDelim
  | Period
  | OneParen
  | TwoParens

derive instance eqListNumberDelim :: Eq ListNumberDelim

instance showListNumberDelim :: Show ListNumberDelim where
  show = case _ of
    DefaultDelim -> "DefaultDelim"
    Period -> "Period"
    OneParen -> "OneParen"
    TwoParens -> "TwoParens"

type ListAttributes =
  { start :: Int
  , numberStyle :: ListNumberStyle
  , numberDelim :: ListNumberDelim
  }

defaultListAttributes :: ListAttributes
defaultListAttributes =
  { start: 1
  , numberStyle: DefaultStyle
  , numberDelim: DefaultDelim
  }

data QuoteType
  = SingleQuote
  | DoubleQuote

derive instance eqQuoteType :: Eq QuoteType

data MathType
  = DisplayMath
  | InlineMath

derive instance eqMathType :: Eq MathType

data Alignment
  = AlignLeft
  | AlignRight
  | AlignCenter
  | AlignDefault

derive instance eqAlignment :: Eq Alignment

data ColWidth
  = ColWidth Number
  | ColWidthDefault

derive instance eqColWidth :: Eq ColWidth

type ColSpec =
  { alignment :: Alignment
  , colWidth :: ColWidth
  }

type Caption =
  { short :: Maybe (Array Inline)
  , body :: Array Block
  }

emptyCaption :: Caption
emptyCaption =
  { short: Nothing
  , body: []
  }

type Cell =
  { attr :: Attr
  , alignment :: Alignment
  , rowSpan :: Int
  , colSpan :: Int
  , blocks :: Array Block
  }

type TableRow =
  { attr :: Attr
  , cells :: Array Cell
  }

type TableHead =
  { attr :: Attr
  , rows :: Array TableRow
  }

type TableBody =
  { attr :: Attr
  , rowHeadColumns :: Int
  , headRows :: Array TableRow
  , bodyRows :: Array TableRow
  }

type TableFoot =
  { attr :: Attr
  , rows :: Array TableRow
  }

data CitationMode
  = AuthorInText
  | SuppressAuthor
  | NormalCitation

derive instance eqCitationMode :: Eq CitationMode

type Citation =
  { citationId :: String
  , citationPrefix :: Array Inline
  , citationSuffix :: Array Inline
  , citationMode :: CitationMode
  , citationNoteNum :: Int
  , citationHash :: Int
  }

newtype Meta = Meta (Map String MetaValue)

emptyMeta :: Meta
emptyMeta = Meta Map.empty

data MetaValue
  = MetaMap (Map String MetaValue)
  | MetaList (Array MetaValue)
  | MetaBool Boolean
  | MetaString String
  | MetaInlines (Array Inline)
  | MetaBlocks (Array Block)

data Pandoc = Pandoc Meta (Array Block)

data Block
  = Plain (Array Inline)
  | Para (Array Inline)
  | LineBlock (Array (Array Inline))
  | CodeBlock Attr String
  | RawBlock Format String
  | BlockQuote (Array Block)
  | OrderedList ListAttributes (Array (Array Block))
  | BulletList (Array (Array Block))
  | DefinitionList (Array (Tuple (Array Inline) (Array (Array Block))))
  | Header Int Attr (Array Inline)
  | HorizontalRule
  | Table Attr Caption (Array ColSpec) TableHead (Array TableBody) TableFoot
  | Figure Attr Caption (Array Block)
  | Div Attr (Array Block)
  | Null

data Inline
  = Str String
  | Emph (Array Inline)
  | Underline (Array Inline)
  | Strong (Array Inline)
  | Strikeout (Array Inline)
  | Superscript (Array Inline)
  | Subscript (Array Inline)
  | SmallCaps (Array Inline)
  | Quoted QuoteType (Array Inline)
  | Cite (Array Citation) (Array Inline)
  | Code Attr String
  | Space
  | SoftBreak
  | LineBreak
  | Math MathType String
  | RawInline Format String
  | Link Attr (Array Inline) Target
  | Image Attr (Array Inline) Target
  | Note (Array Block)
  | Span Attr (Array Inline)

derive instance eqMeta :: Eq Meta
derive instance eqMetaValue :: Eq MetaValue
derive instance eqPandoc :: Eq Pandoc
derive instance eqBlock :: Eq Block
derive instance eqInline :: Eq Inline

-- | Extract plain text from an array of inlines (matches Text.Pandoc.Shared.stringify).
stringifyInlines :: Array Inline -> String
stringifyInlines inlines = ST.run do
  buf <- STArray.new
  emitInlines buf inlines
  arr <- STArray.unsafeFreeze buf
  pure (String.joinWith "" arr)

stringifyInline :: Inline -> String
stringifyInline il = stringifyInlines [ il ]

stringifyBlocks :: Array Block -> String
stringifyBlocks blocks = ST.run do
  buf <- STArray.new
  emitBlocks buf blocks
  arr <- STArray.unsafeFreeze buf
  pure (String.joinWith "" arr)

emitInline :: forall r. STArray r String -> Inline -> ST r Unit
emitInline buf = case _ of
  Str s -> void (STArray.push s buf)
  Space -> void (STArray.push " " buf)
  SoftBreak -> void (STArray.push " " buf)
  LineBreak -> void (STArray.push " " buf)
  Code _ s -> void (STArray.push s buf)
  Math _ s -> void (STArray.push s buf)
  RawInline _ _ -> pure unit
  Emph xs -> emitInlines buf xs
  Underline xs -> emitInlines buf xs
  Strong xs -> emitInlines buf xs
  Strikeout xs -> emitInlines buf xs
  Superscript xs -> emitInlines buf xs
  Subscript xs -> emitInlines buf xs
  SmallCaps xs -> emitInlines buf xs
  Quoted SingleQuote xs -> do
    void (STArray.push "'" buf)
    emitInlines buf xs
    void (STArray.push "'" buf)
  Quoted DoubleQuote xs -> do
    void (STArray.push "\"" buf)
    emitInlines buf xs
    void (STArray.push "\"" buf)
  Cite _ xs -> emitInlines buf xs
  Link _ xs _ -> emitInlines buf xs
  Image _ xs _ -> emitInlines buf xs
  Span _ xs -> emitInlines buf xs
  Note _ -> pure unit

emitInlines :: forall r. STArray r String -> Array Inline -> ST r Unit
emitInlines buf xs =
  ST.for 0 (Array.length xs) \i ->
    emitInline buf (unsafePartial (Array.unsafeIndex xs i))

emitBlock :: forall r. STArray r String -> Block -> ST r Unit
emitBlock buf = case _ of
  Plain xs -> emitInlines buf xs
  Para xs -> emitInlines buf xs
  LineBlock lines ->
    ST.for 0 (Array.length lines) \i -> do
      when (i > 0) (void (STArray.push "\n" buf))
      emitInlines buf (unsafePartial (Array.unsafeIndex lines i))
  CodeBlock _ s -> void (STArray.push s buf)
  RawBlock _ _ -> pure unit
  BlockQuote bs -> emitBlocks buf bs
  OrderedList _ items ->
    ST.for 0 (Array.length items) \i -> do
      when (i > 0) (void (STArray.push " " buf))
      emitBlocks buf (unsafePartial (Array.unsafeIndex items i))
  BulletList items ->
    ST.for 0 (Array.length items) \i -> do
      when (i > 0) (void (STArray.push " " buf))
      emitBlocks buf (unsafePartial (Array.unsafeIndex items i))
  DefinitionList defs ->
    ST.for 0 (Array.length defs) \i -> do
      let Tuple term bodies = unsafePartial (Array.unsafeIndex defs i)
      when (i > 0) (void (STArray.push " " buf))
      emitInlines buf term
      ST.for 0 (Array.length bodies) \j -> do
        void (STArray.push " " buf)
        emitBlocks buf (unsafePartial (Array.unsafeIndex bodies j))
  Header _ _ xs -> emitInlines buf xs
  HorizontalRule -> pure unit
  Table _ cap _ th tbs tf -> do
    emitBlocks buf cap.body
    emitRows buf th.rows
    ST.for 0 (Array.length tbs) \i -> do
      let tb = unsafePartial (Array.unsafeIndex tbs i)
      emitRows buf tb.headRows
      emitRows buf tb.bodyRows
    emitRows buf tf.rows
  Figure _ cap bs -> do
    emitBlocks buf cap.body
    emitBlocks buf bs
  Div _ bs -> emitBlocks buf bs
  Null -> pure unit

emitRows :: forall r. STArray r String -> Array TableRow -> ST r Unit
emitRows buf rows =
  ST.for 0 (Array.length rows) \i -> do
    let row = unsafePartial (Array.unsafeIndex rows i)
    ST.for 0 (Array.length row.cells) \j -> do
      let cell = unsafePartial (Array.unsafeIndex row.cells j)
      emitBlocks buf cell.blocks

emitBlocks :: forall r. STArray r String -> Array Block -> ST r Unit
emitBlocks buf bs =
  ST.for 0 (Array.length bs) \i -> do
    when (i > 0) (void (STArray.push " " buf))
    emitBlock buf (unsafePartial (Array.unsafeIndex bs i))
