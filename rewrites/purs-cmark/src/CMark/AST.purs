module CMark.AST
  ( Options
  , commonmarkOptions
  , gfmOptions
  , Alignment(..)
  , ListType(..)
  , ListData
  , LinkDef
  , RefMap
  , Block(..)
  , Inline(..)
  ) where

import Prelude

import Data.Map (Map)
import Data.Maybe (Maybe)

type Options =
  { gfmTables :: Boolean
  , gfmStrikethrough :: Boolean
  , gfmAutolinks :: Boolean
  , gfmTaskLists :: Boolean
  }

commonmarkOptions :: Options
commonmarkOptions =
  { gfmTables: false
  , gfmStrikethrough: false
  , gfmAutolinks: false
  , gfmTaskLists: false
  }

gfmOptions :: Options
gfmOptions =
  { gfmTables: true
  , gfmStrikethrough: true
  , gfmAutolinks: true
  , gfmTaskLists: true
  }

data Alignment
  = AlignNone
  | AlignLeft
  | AlignCenter
  | AlignRight

derive instance eqAlignment :: Eq Alignment

data ListType
  = Bullet Char
  | Ordered Int Char

derive instance eqListType :: Eq ListType

type ListData =
  { listType :: ListType
  , tight :: Boolean
  }

type LinkDef =
  { dest :: String
  , title :: String
  }

type RefMap = Map String LinkDef

data Block
  = Document (Array Block)
  | BlockQuote (Array Block)
  | List ListData (Array { task :: Maybe Boolean, blocks :: Array Block })
  | ThematicBreak
  | Heading Int (Array Inline)
  | CodeBlock { info :: String, literal :: String }
  | HtmlBlock String
  | Paragraph (Array Inline)
  | Table (Array Alignment) (Array (Array Inline)) (Array (Array (Array Inline)))

data Inline
  = Text String
  | SoftBreak
  | HardBreak
  | CodeSpan String
  | HtmlInline String
  | Emph (Array Inline)
  | Strong (Array Inline)
  | Del (Array Inline)
  | Link { dest :: String, title :: String, children :: Array Inline }
  | Image { dest :: String, title :: String, children :: Array Inline }
