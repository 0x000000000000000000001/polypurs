module Pandoc.Walk
  ( class Walkable
  , walk
  , query
  , walkBlock
  , walkBlocks
  , walkInline
  , walkInlines
  , queryBlock
  , queryInline
  ) where

import Prelude

import Data.Foldable (foldMap)
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Pandoc.Types
  ( Block(..)
  , Caption
  , Cell
  , Citation
  , Inline(..)
  , Meta(..)
  , MetaValue(..)
  , Pandoc(..)
  , TableRow
  , TableBody
  , TableFoot
  , TableHead
  )

-- | Generic bottom-up AST transformation and top-down monoidal query,
-- | faithfully matching Haskell's `Text.Pandoc.Walk.Walkable`.
class Walkable a b where
  walk :: (a -> a) -> b -> b
  query :: forall m. Monoid m => (a -> m) -> b -> m

instance walkableInlineInline :: Walkable Inline Inline where
  walk = walkInlineInInline
  query = queryInlineInInline

instance walkableInlineBlock :: Walkable Inline Block where
  walk = walkInlineInBlock
  query = queryInlineInBlock

instance walkableInlinePandoc :: Walkable Inline Pandoc where
  walk = walkInline
  query = queryInline

instance walkableBlockBlock :: Walkable Block Block where
  walk = walkBlockInBlock
  query = queryBlockInBlock

instance walkableBlockPandoc :: Walkable Block Pandoc where
  walk = walkBlock
  query = queryBlock

instance walkableBlocksPandoc :: Walkable (Array Block) Pandoc where
  walk = walkBlocks
  query f (Pandoc m bs) = queryBlocksInMeta f m <> queryBlocksInBlocks f bs

instance walkableInlinesPandoc :: Walkable (Array Inline) Pandoc where
  walk = walkInlines
  query f (Pandoc m bs) = queryInlinesInMeta f m <> foldMap (queryInlinesInBlock f) bs

-- ---------------------------------------------------------------------------
-- Direct top-level Pandoc combinators
-- ---------------------------------------------------------------------------

walkBlock :: (Block -> Block) -> Pandoc -> Pandoc
walkBlock f (Pandoc m bs) =
  Pandoc (walkBlockInMeta f m) (map (walkBlockInBlock f) bs)

walkBlocks :: (Array Block -> Array Block) -> Pandoc -> Pandoc
walkBlocks f (Pandoc m bs) =
  Pandoc (walkBlocksInMeta f m) (walkBlocksInBlocks f bs)

walkInline :: (Inline -> Inline) -> Pandoc -> Pandoc
walkInline f (Pandoc m bs) =
  Pandoc (walkInlineInMeta f m) (map (walkInlineInBlock f) bs)

walkInlines :: (Array Inline -> Array Inline) -> Pandoc -> Pandoc
walkInlines f (Pandoc m bs) =
  Pandoc (walkInlinesInMeta f m) (map (walkInlinesInBlock f) bs)

queryBlock :: forall m. Monoid m => (Block -> m) -> Pandoc -> m
queryBlock f (Pandoc m bs) =
  queryBlockInMeta f m <> foldMap (queryBlockInBlock f) bs

queryInline :: forall m. Monoid m => (Inline -> m) -> Pandoc -> m
queryInline f (Pandoc m bs) =
  queryInlineInMeta f m <> foldMap (queryInlineInBlock f) bs

-- ---------------------------------------------------------------------------
-- Inline -> Inline traversals (bottom-up)
-- ---------------------------------------------------------------------------

walkInlineInInline :: (Inline -> Inline) -> Inline -> Inline
walkInlineInInline f il = f (walkChildren il)
  where
  walkChildren = case _ of
    Emph xs -> Emph (map (walkInlineInInline f) xs)
    Underline xs -> Underline (map (walkInlineInInline f) xs)
    Strong xs -> Strong (map (walkInlineInInline f) xs)
    Strikeout xs -> Strikeout (map (walkInlineInInline f) xs)
    Superscript xs -> Superscript (map (walkInlineInInline f) xs)
    Subscript xs -> Subscript (map (walkInlineInInline f) xs)
    SmallCaps xs -> SmallCaps (map (walkInlineInInline f) xs)
    Quoted qt xs -> Quoted qt (map (walkInlineInInline f) xs)
    Cite cs xs -> Cite (map (walkInlineInCitation f) cs) (map (walkInlineInInline f) xs)
    Link attr xs target -> Link attr (map (walkInlineInInline f) xs) target
    Image attr xs target -> Image attr (map (walkInlineInInline f) xs) target
    Note bs -> Note (map (walkInlineInBlock f) bs)
    Span attr xs -> Span attr (map (walkInlineInInline f) xs)
    other -> other

walkInlineInCitation :: (Inline -> Inline) -> Citation -> Citation
walkInlineInCitation f c =
  c
    { citationPrefix = map (walkInlineInInline f) c.citationPrefix
    , citationSuffix = map (walkInlineInInline f) c.citationSuffix
    }

walkInlineInBlock :: (Inline -> Inline) -> Block -> Block
walkInlineInBlock f = case _ of
  Plain xs -> Plain (map (walkInlineInInline f) xs)
  Para xs -> Para (map (walkInlineInInline f) xs)
  LineBlock xss -> LineBlock (map (map (walkInlineInInline f)) xss)
  BlockQuote bs -> BlockQuote (map (walkInlineInBlock f) bs)
  OrderedList la items -> OrderedList la (map (map (walkInlineInBlock f)) items)
  BulletList items -> BulletList (map (map (walkInlineInBlock f)) items)
  DefinitionList defs ->
    DefinitionList
      ( map
          (\(Tuple term bodies) -> Tuple (map (walkInlineInInline f) term) (map (map (walkInlineInBlock f)) bodies))
          defs
      )
  Header lvl attr xs -> Header lvl attr (map (walkInlineInInline f) xs)
  Table attr cap specs th tbs tf ->
    Table attr (walkInlineInCaption f cap) specs (walkInlineInTableHead f th)
      (map (walkInlineInTableBody f) tbs)
      (walkInlineInTableFoot f tf)
  Figure attr cap bs -> Figure attr (walkInlineInCaption f cap) (map (walkInlineInBlock f) bs)
  Div attr bs -> Div attr (map (walkInlineInBlock f) bs)
  other -> other

walkInlineInCaption :: (Inline -> Inline) -> Caption -> Caption
walkInlineInCaption f cap =
  { short: map (map (walkInlineInInline f)) cap.short
  , body: map (walkInlineInBlock f) cap.body
  }

walkInlineInCell :: (Inline -> Inline) -> Cell -> Cell
walkInlineInCell f c = c { blocks = map (walkInlineInBlock f) c.blocks }

walkInlineInRow :: (Inline -> Inline) -> TableRow -> TableRow
walkInlineInRow f r = r { cells = map (walkInlineInCell f) r.cells }

walkInlineInTableHead :: (Inline -> Inline) -> TableHead -> TableHead
walkInlineInTableHead f th = th { rows = map (walkInlineInRow f) th.rows }

walkInlineInTableBody :: (Inline -> Inline) -> TableBody -> TableBody
walkInlineInTableBody f tb =
  tb
    { headRows = map (walkInlineInRow f) tb.headRows
    , bodyRows = map (walkInlineInRow f) tb.bodyRows
    }

walkInlineInTableFoot :: (Inline -> Inline) -> TableFoot -> TableFoot
walkInlineInTableFoot f tf = tf { rows = map (walkInlineInRow f) tf.rows }

walkInlineInMeta :: (Inline -> Inline) -> Meta -> Meta
walkInlineInMeta f (Meta mp) = Meta (map (walkInlineInMetaValue f) mp)

walkInlineInMetaValue :: (Inline -> Inline) -> MetaValue -> MetaValue
walkInlineInMetaValue f = case _ of
  MetaMap mp -> MetaMap (map (walkInlineInMetaValue f) mp)
  MetaList vs -> MetaList (map (walkInlineInMetaValue f) vs)
  MetaInlines xs -> MetaInlines (map (walkInlineInInline f) xs)
  MetaBlocks bs -> MetaBlocks (map (walkInlineInBlock f) bs)
  other -> other

-- ---------------------------------------------------------------------------
-- Array Inline -> Array Inline traversals (bottom-up)
-- ---------------------------------------------------------------------------

walkInlinesInInlines :: (Array Inline -> Array Inline) -> Array Inline -> Array Inline
walkInlinesInInlines f xs = f (map (walkInlinesInInline f) xs)

walkInlinesInInline :: (Array Inline -> Array Inline) -> Inline -> Inline
walkInlinesInInline f = case _ of
  Emph xs -> Emph (walkInlinesInInlines f xs)
  Underline xs -> Underline (walkInlinesInInlines f xs)
  Strong xs -> Strong (walkInlinesInInlines f xs)
  Strikeout xs -> Strikeout (walkInlinesInInlines f xs)
  Superscript xs -> Superscript (walkInlinesInInlines f xs)
  Subscript xs -> Subscript (walkInlinesInInlines f xs)
  SmallCaps xs -> SmallCaps (walkInlinesInInlines f xs)
  Quoted qt xs -> Quoted qt (walkInlinesInInlines f xs)
  Cite cs xs -> Cite (map (walkInlinesInCitation f) cs) (walkInlinesInInlines f xs)
  Link attr xs target -> Link attr (walkInlinesInInlines f xs) target
  Image attr xs target -> Image attr (walkInlinesInInlines f xs) target
  Note bs -> Note (map (walkInlinesInBlock f) bs)
  Span attr xs -> Span attr (walkInlinesInInlines f xs)
  other -> other

walkInlinesInCitation :: (Array Inline -> Array Inline) -> Citation -> Citation
walkInlinesInCitation f c =
  c
    { citationPrefix = walkInlinesInInlines f c.citationPrefix
    , citationSuffix = walkInlinesInInlines f c.citationSuffix
    }

walkInlinesInBlock :: (Array Inline -> Array Inline) -> Block -> Block
walkInlinesInBlock f = case _ of
  Plain xs -> Plain (walkInlinesInInlines f xs)
  Para xs -> Para (walkInlinesInInlines f xs)
  LineBlock xss -> LineBlock (map (walkInlinesInInlines f) xss)
  BlockQuote bs -> BlockQuote (map (walkInlinesInBlock f) bs)
  OrderedList la items -> OrderedList la (map (map (walkInlinesInBlock f)) items)
  BulletList items -> BulletList (map (map (walkInlinesInBlock f)) items)
  DefinitionList defs ->
    DefinitionList
      ( map
          (\(Tuple term bodies) -> Tuple (walkInlinesInInlines f term) (map (map (walkInlinesInBlock f)) bodies))
          defs
      )
  Header lvl attr xs -> Header lvl attr (walkInlinesInInlines f xs)
  Table attr cap specs th tbs tf ->
    Table attr (walkInlinesInCaption f cap) specs
      (th { rows = map (\r -> r { cells = map (\c -> c { blocks = map (walkInlinesInBlock f) c.blocks }) r.cells }) th.rows })
      (map (\tb -> tb
        { headRows = map (\r -> r { cells = map (\c -> c { blocks = map (walkInlinesInBlock f) c.blocks }) r.cells }) tb.headRows
        , bodyRows = map (\r -> r { cells = map (\c -> c { blocks = map (walkInlinesInBlock f) c.blocks }) r.cells }) tb.bodyRows
        }) tbs)
      (tf { rows = map (\r -> r { cells = map (\c -> c { blocks = map (walkInlinesInBlock f) c.blocks }) r.cells }) tf.rows })
  Figure attr cap bs -> Figure attr (walkInlinesInCaption f cap) (map (walkInlinesInBlock f) bs)
  Div attr bs -> Div attr (map (walkInlinesInBlock f) bs)
  other -> other

walkInlinesInCaption :: (Array Inline -> Array Inline) -> Caption -> Caption
walkInlinesInCaption f cap =
  { short: map (walkInlinesInInlines f) cap.short
  , body: map (walkInlinesInBlock f) cap.body
  }

walkInlinesInMeta :: (Array Inline -> Array Inline) -> Meta -> Meta
walkInlinesInMeta f (Meta mp) = Meta (map (walkInlinesInMetaValue f) mp)

walkInlinesInMetaValue :: (Array Inline -> Array Inline) -> MetaValue -> MetaValue
walkInlinesInMetaValue f = case _ of
  MetaMap mp -> MetaMap (map (walkInlinesInMetaValue f) mp)
  MetaList vs -> MetaList (map (walkInlinesInMetaValue f) vs)
  MetaInlines xs -> MetaInlines (walkInlinesInInlines f xs)
  MetaBlocks bs -> MetaBlocks (map (walkInlinesInBlock f) bs)
  other -> other

-- ---------------------------------------------------------------------------
-- Block -> Block traversals (bottom-up)
-- ---------------------------------------------------------------------------

walkBlockInBlock :: (Block -> Block) -> Block -> Block
walkBlockInBlock f blk = f (walkChildren blk)
  where
  walkChildren = case _ of
    Plain xs -> Plain (map (walkBlockInInline f) xs)
    Para xs -> Para (map (walkBlockInInline f) xs)
    LineBlock xss -> LineBlock (map (map (walkBlockInInline f)) xss)
    BlockQuote bs -> BlockQuote (map (walkBlockInBlock f) bs)
    OrderedList la items -> OrderedList la (map (map (walkBlockInBlock f)) items)
    BulletList items -> BulletList (map (map (walkBlockInBlock f)) items)
    DefinitionList defs ->
      DefinitionList
        ( map
            (\(Tuple term bodies) -> Tuple (map (walkBlockInInline f) term) (map (map (walkBlockInBlock f)) bodies))
            defs
        )
    Header lvl attr xs -> Header lvl attr (map (walkBlockInInline f) xs)
    Table attr cap specs th tbs tf ->
      Table attr (walkBlockInCaption f cap) specs (walkBlockInTableHead f th)
        (map (walkBlockInTableBody f) tbs)
        (walkBlockInTableFoot f tf)
    Figure attr cap bs -> Figure attr (walkBlockInCaption f cap) (map (walkBlockInBlock f) bs)
    Div attr bs -> Div attr (map (walkBlockInBlock f) bs)
    other -> other

walkBlockInInline :: (Block -> Block) -> Inline -> Inline
walkBlockInInline f = case _ of
  Emph xs -> Emph (map (walkBlockInInline f) xs)
  Underline xs -> Underline (map (walkBlockInInline f) xs)
  Strong xs -> Strong (map (walkBlockInInline f) xs)
  Strikeout xs -> Strikeout (map (walkBlockInInline f) xs)
  Superscript xs -> Superscript (map (walkBlockInInline f) xs)
  Subscript xs -> Subscript (map (walkBlockInInline f) xs)
  SmallCaps xs -> SmallCaps (map (walkBlockInInline f) xs)
  Quoted qt xs -> Quoted qt (map (walkBlockInInline f) xs)
  Cite cs xs ->
    Cite
      (map (\c -> c { citationPrefix = map (walkBlockInInline f) c.citationPrefix, citationSuffix = map (walkBlockInInline f) c.citationSuffix }) cs)
      (map (walkBlockInInline f) xs)
  Link attr xs target -> Link attr (map (walkBlockInInline f) xs) target
  Image attr xs target -> Image attr (map (walkBlockInInline f) xs) target
  Note bs -> Note (map (walkBlockInBlock f) bs)
  Span attr xs -> Span attr (map (walkBlockInInline f) xs)
  other -> other

walkBlockInCaption :: (Block -> Block) -> Caption -> Caption
walkBlockInCaption f cap =
  { short: map (map (walkBlockInInline f)) cap.short
  , body: map (walkBlockInBlock f) cap.body
  }

walkBlockInRow :: (Block -> Block) -> TableRow -> TableRow
walkBlockInRow f r = r { cells = map (\c -> c { blocks = map (walkBlockInBlock f) c.blocks }) r.cells }

walkBlockInTableHead :: (Block -> Block) -> TableHead -> TableHead
walkBlockInTableHead f th = th { rows = map (walkBlockInRow f) th.rows }

walkBlockInTableBody :: (Block -> Block) -> TableBody -> TableBody
walkBlockInTableBody f tb =
  tb
    { headRows = map (walkBlockInRow f) tb.headRows
    , bodyRows = map (walkBlockInRow f) tb.bodyRows
    }

walkBlockInTableFoot :: (Block -> Block) -> TableFoot -> TableFoot
walkBlockInTableFoot f tf = tf { rows = map (walkBlockInRow f) tf.rows }

walkBlockInMeta :: (Block -> Block) -> Meta -> Meta
walkBlockInMeta f (Meta mp) = Meta (map (walkBlockInMetaValue f) mp)

walkBlockInMetaValue :: (Block -> Block) -> MetaValue -> MetaValue
walkBlockInMetaValue f = case _ of
  MetaMap mp -> MetaMap (map (walkBlockInMetaValue f) mp)
  MetaList vs -> MetaList (map (walkBlockInMetaValue f) vs)
  MetaInlines xs -> MetaInlines (map (walkBlockInInline f) xs)
  MetaBlocks bs -> MetaBlocks (map (walkBlockInBlock f) bs)
  other -> other

-- ---------------------------------------------------------------------------
-- Array Block -> Array Block traversals (bottom-up)
-- ---------------------------------------------------------------------------

walkBlocksInBlocks :: (Array Block -> Array Block) -> Array Block -> Array Block
walkBlocksInBlocks f bs = f (map (walkBlocksInBlock f) bs)

walkBlocksInBlock :: (Array Block -> Array Block) -> Block -> Block
walkBlocksInBlock f = case _ of
  Plain xs -> Plain (map (walkBlocksInInline f) xs)
  Para xs -> Para (map (walkBlocksInInline f) xs)
  LineBlock xss -> LineBlock (map (map (walkBlocksInInline f)) xss)
  BlockQuote bs -> BlockQuote (walkBlocksInBlocks f bs)
  OrderedList la items -> OrderedList la (map (walkBlocksInBlocks f) items)
  BulletList items -> BulletList (map (walkBlocksInBlocks f) items)
  DefinitionList defs ->
    DefinitionList
      ( map
          (\(Tuple term bodies) -> Tuple (map (walkBlocksInInline f) term) (map (walkBlocksInBlocks f) bodies))
          defs
      )
  Header lvl attr xs -> Header lvl attr (map (walkBlocksInInline f) xs)
  Table attr cap specs th tbs tf ->
    Table attr (walkBlocksInCaption f cap) specs
      (th { rows = map (\r -> r { cells = map (\c -> c { blocks = walkBlocksInBlocks f c.blocks }) r.cells }) th.rows })
      (map (\tb -> tb
        { headRows = map (\r -> r { cells = map (\c -> c { blocks = walkBlocksInBlocks f c.blocks }) r.cells }) tb.headRows
        , bodyRows = map (\r -> r { cells = map (\c -> c { blocks = walkBlocksInBlocks f c.blocks }) r.cells }) tb.bodyRows
        }) tbs)
      (tf { rows = map (\r -> r { cells = map (\c -> c { blocks = walkBlocksInBlocks f c.blocks }) r.cells }) tf.rows })
  Figure attr cap bs -> Figure attr (walkBlocksInCaption f cap) (walkBlocksInBlocks f bs)
  Div attr bs -> Div attr (walkBlocksInBlocks f bs)
  other -> other

walkBlocksInInline :: (Array Block -> Array Block) -> Inline -> Inline
walkBlocksInInline f = case _ of
  Emph xs -> Emph (map (walkBlocksInInline f) xs)
  Underline xs -> Underline (map (walkBlocksInInline f) xs)
  Strong xs -> Strong (map (walkBlocksInInline f) xs)
  Strikeout xs -> Strikeout (map (walkBlocksInInline f) xs)
  Superscript xs -> Superscript (map (walkBlocksInInline f) xs)
  Subscript xs -> Subscript (map (walkBlocksInInline f) xs)
  SmallCaps xs -> SmallCaps (map (walkBlocksInInline f) xs)
  Quoted qt xs -> Quoted qt (map (walkBlocksInInline f) xs)
  Cite cs xs ->
    Cite
      (map (\c -> c { citationPrefix = map (walkBlocksInInline f) c.citationPrefix, citationSuffix = map (walkBlocksInInline f) c.citationSuffix }) cs)
      (map (walkBlocksInInline f) xs)
  Link attr xs target -> Link attr (map (walkBlocksInInline f) xs) target
  Image attr xs target -> Image attr (map (walkBlocksInInline f) xs) target
  Note bs -> Note (walkBlocksInBlocks f bs)
  Span attr xs -> Span attr (map (walkBlocksInInline f) xs)
  other -> other

walkBlocksInCaption :: (Array Block -> Array Block) -> Caption -> Caption
walkBlocksInCaption f cap =
  { short: map (map (walkBlocksInInline f)) cap.short
  , body: walkBlocksInBlocks f cap.body
  }

walkBlocksInMeta :: (Array Block -> Array Block) -> Meta -> Meta
walkBlocksInMeta f (Meta mp) = Meta (map (walkBlocksInMetaValue f) mp)

walkBlocksInMetaValue :: (Array Block -> Array Block) -> MetaValue -> MetaValue
walkBlocksInMetaValue f = case _ of
  MetaMap mp -> MetaMap (map (walkBlocksInMetaValue f) mp)
  MetaList vs -> MetaList (map (walkBlocksInMetaValue f) vs)
  MetaInlines xs -> MetaInlines (map (walkBlocksInInline f) xs)
  MetaBlocks bs -> MetaBlocks (walkBlocksInBlocks f bs)
  other -> other

-- ---------------------------------------------------------------------------
-- Monoidal Queries (top-down left-to-right, matching Text.Pandoc.Walk.query)
-- ---------------------------------------------------------------------------

queryInlineInInline :: forall m. Monoid m => (Inline -> m) -> Inline -> m
queryInlineInInline f il = f il <> queryChildren il
  where
  queryChildren = case _ of
    Emph xs -> foldMap (queryInlineInInline f) xs
    Underline xs -> foldMap (queryInlineInInline f) xs
    Strong xs -> foldMap (queryInlineInInline f) xs
    Strikeout xs -> foldMap (queryInlineInInline f) xs
    Superscript xs -> foldMap (queryInlineInInline f) xs
    Subscript xs -> foldMap (queryInlineInInline f) xs
    SmallCaps xs -> foldMap (queryInlineInInline f) xs
    Quoted _ xs -> foldMap (queryInlineInInline f) xs
    Cite cs xs ->
      foldMap (\c -> foldMap (queryInlineInInline f) c.citationPrefix <> foldMap (queryInlineInInline f) c.citationSuffix) cs
        <> foldMap (queryInlineInInline f) xs
    Link _ xs _ -> foldMap (queryInlineInInline f) xs
    Image _ xs _ -> foldMap (queryInlineInInline f) xs
    Note bs -> foldMap (queryInlineInBlock f) bs
    Span _ xs -> foldMap (queryInlineInInline f) xs
    _ -> mempty

queryInlineInBlock :: forall m. Monoid m => (Inline -> m) -> Block -> m
queryInlineInBlock f = case _ of
  Plain xs -> foldMap (queryInlineInInline f) xs
  Para xs -> foldMap (queryInlineInInline f) xs
  LineBlock xss -> foldMap (foldMap (queryInlineInInline f)) xss
  BlockQuote bs -> foldMap (queryInlineInBlock f) bs
  OrderedList _ items -> foldMap (foldMap (queryInlineInBlock f)) items
  BulletList items -> foldMap (foldMap (queryInlineInBlock f)) items
  DefinitionList defs ->
    foldMap (\(Tuple term bodies) -> foldMap (queryInlineInInline f) term <> foldMap (foldMap (queryInlineInBlock f)) bodies) defs
  Header _ _ xs -> foldMap (queryInlineInInline f) xs
  Table _ cap _ th tbs tf ->
    queryInlineInCaption f cap
      <> queryInlineInRows f th.rows
      <> foldMap (\tb -> queryInlineInRows f tb.headRows <> queryInlineInRows f tb.bodyRows) tbs
      <> queryInlineInRows f tf.rows
  Figure _ cap bs -> queryInlineInCaption f cap <> foldMap (queryInlineInBlock f) bs
  Div _ bs -> foldMap (queryInlineInBlock f) bs
  _ -> mempty

queryInlineInCaption :: forall m. Monoid m => (Inline -> m) -> Caption -> m
queryInlineInCaption f cap =
  foldMap (foldMap (queryInlineInInline f)) cap.short <> foldMap (queryInlineInBlock f) cap.body

queryInlineInRows :: forall m. Monoid m => (Inline -> m) -> Array TableRow -> m
queryInlineInRows f = foldMap (\r -> foldMap (\c -> foldMap (queryInlineInBlock f) c.blocks) r.cells)

queryInlineInMeta :: forall m. Monoid m => (Inline -> m) -> Meta -> m
queryInlineInMeta f (Meta mp) = foldMap (queryInlineInMetaValue f) (Map.values mp)

queryInlineInMetaValue :: forall m. Monoid m => (Inline -> m) -> MetaValue -> m
queryInlineInMetaValue f = case _ of
  MetaMap mp -> foldMap (queryInlineInMetaValue f) (Map.values mp)
  MetaList vs -> foldMap (queryInlineInMetaValue f) vs
  MetaInlines xs -> foldMap (queryInlineInInline f) xs
  MetaBlocks bs -> foldMap (queryInlineInBlock f) bs
  _ -> mempty

queryBlockInBlock :: forall m. Monoid m => (Block -> m) -> Block -> m
queryBlockInBlock f blk = f blk <> queryChildren blk
  where
  queryChildren = case _ of
    Plain xs -> foldMap (queryBlockInInline f) xs
    Para xs -> foldMap (queryBlockInInline f) xs
    LineBlock xss -> foldMap (foldMap (queryBlockInInline f)) xss
    BlockQuote bs -> foldMap (queryBlockInBlock f) bs
    OrderedList _ items -> foldMap (foldMap (queryBlockInBlock f)) items
    BulletList items -> foldMap (foldMap (queryBlockInBlock f)) items
    DefinitionList defs ->
      foldMap (\(Tuple term bodies) -> foldMap (queryBlockInInline f) term <> foldMap (foldMap (queryBlockInBlock f)) bodies) defs
    Header _ _ xs -> foldMap (queryBlockInInline f) xs
    Table _ cap _ th tbs tf ->
      queryBlockInCaption f cap
        <> queryBlockInRows f th.rows
        <> foldMap (\tb -> queryBlockInRows f tb.headRows <> queryBlockInRows f tb.bodyRows) tbs
        <> queryBlockInRows f tf.rows
    Figure _ cap bs -> queryBlockInCaption f cap <> foldMap (queryBlockInBlock f) bs
    Div _ bs -> foldMap (queryBlockInBlock f) bs
    _ -> mempty

queryBlockInInline :: forall m. Monoid m => (Block -> m) -> Inline -> m
queryBlockInInline f = case _ of
  Emph xs -> foldMap (queryBlockInInline f) xs
  Underline xs -> foldMap (queryBlockInInline f) xs
  Strong xs -> foldMap (queryBlockInInline f) xs
  Strikeout xs -> foldMap (queryBlockInInline f) xs
  Superscript xs -> foldMap (queryBlockInInline f) xs
  Subscript xs -> foldMap (queryBlockInInline f) xs
  SmallCaps xs -> foldMap (queryBlockInInline f) xs
  Quoted _ xs -> foldMap (queryBlockInInline f) xs
  Cite cs xs ->
    foldMap (\c -> foldMap (queryBlockInInline f) c.citationPrefix <> foldMap (queryBlockInInline f) c.citationSuffix) cs
      <> foldMap (queryBlockInInline f) xs
  Link _ xs _ -> foldMap (queryBlockInInline f) xs
  Image _ xs _ -> foldMap (queryBlockInInline f) xs
  Note bs -> foldMap (queryBlockInBlock f) bs
  Span _ xs -> foldMap (queryBlockInInline f) xs
  _ -> mempty

queryBlockInCaption :: forall m. Monoid m => (Block -> m) -> Caption -> m
queryBlockInCaption f cap =
  foldMap (foldMap (queryBlockInInline f)) cap.short <> foldMap (queryBlockInBlock f) cap.body

queryBlockInRows :: forall m. Monoid m => (Block -> m) -> Array TableRow -> m
queryBlockInRows f = foldMap (\r -> foldMap (\c -> foldMap (queryBlockInBlock f) c.blocks) r.cells)

queryBlockInMeta :: forall m. Monoid m => (Block -> m) -> Meta -> m
queryBlockInMeta f (Meta mp) = foldMap (queryBlockInMetaValue f) (Map.values mp)

queryBlockInMetaValue :: forall m. Monoid m => (Block -> m) -> MetaValue -> m
queryBlockInMetaValue f = case _ of
  MetaMap mp -> foldMap (queryBlockInMetaValue f) (Map.values mp)
  MetaList vs -> foldMap (queryBlockInMetaValue f) vs
  MetaInlines xs -> foldMap (queryBlockInInline f) xs
  MetaBlocks bs -> foldMap (queryBlockInBlock f) bs
  _ -> mempty

queryBlocksInBlocks :: forall m. Monoid m => (Array Block -> m) -> Array Block -> m
queryBlocksInBlocks f bs = f bs <> foldMap (queryBlocksInBlock f) bs

queryBlocksInBlock :: forall m. Monoid m => (Array Block -> m) -> Block -> m
queryBlocksInBlock f = case _ of
  Plain xs -> foldMap (queryBlocksInInline f) xs
  Para xs -> foldMap (queryBlocksInInline f) xs
  LineBlock xss -> foldMap (foldMap (queryBlocksInInline f)) xss
  BlockQuote bs -> queryBlocksInBlocks f bs
  OrderedList _ items -> foldMap (queryBlocksInBlocks f) items
  BulletList items -> foldMap (queryBlocksInBlocks f) items
  DefinitionList defs ->
    foldMap (\(Tuple term bodies) -> foldMap (queryBlocksInInline f) term <> foldMap (queryBlocksInBlocks f) bodies) defs
  Header _ _ xs -> foldMap (queryBlocksInInline f) xs
  Table _ cap _ th tbs tf ->
    foldMap (foldMap (queryBlocksInInline f)) cap.short <> queryBlocksInBlocks f cap.body
      <> foldMap (\r -> foldMap (\c -> queryBlocksInBlocks f c.blocks) r.cells) th.rows
      <> foldMap (\tb ->
          foldMap (\r -> foldMap (\c -> queryBlocksInBlocks f c.blocks) r.cells) tb.headRows
            <> foldMap (\r -> foldMap (\c -> queryBlocksInBlocks f c.blocks) r.cells) tb.bodyRows) tbs
      <> foldMap (\r -> foldMap (\c -> queryBlocksInBlocks f c.blocks) r.cells) tf.rows
  Figure _ cap bs ->
    foldMap (foldMap (queryBlocksInInline f)) cap.short <> queryBlocksInBlocks f cap.body <> queryBlocksInBlocks f bs
  Div _ bs -> queryBlocksInBlocks f bs
  _ -> mempty

queryBlocksInInline :: forall m. Monoid m => (Array Block -> m) -> Inline -> m
queryBlocksInInline f = case _ of
  Emph xs -> foldMap (queryBlocksInInline f) xs
  Underline xs -> foldMap (queryBlocksInInline f) xs
  Strong xs -> foldMap (queryBlocksInInline f) xs
  Strikeout xs -> foldMap (queryBlocksInInline f) xs
  Superscript xs -> foldMap (queryBlocksInInline f) xs
  Subscript xs -> foldMap (queryBlocksInInline f) xs
  SmallCaps xs -> foldMap (queryBlocksInInline f) xs
  Quoted _ xs -> foldMap (queryBlocksInInline f) xs
  Cite cs xs ->
    foldMap (\c -> foldMap (queryBlocksInInline f) c.citationPrefix <> foldMap (queryBlocksInInline f) c.citationSuffix) cs
      <> foldMap (queryBlocksInInline f) xs
  Link _ xs _ -> foldMap (queryBlocksInInline f) xs
  Image _ xs _ -> foldMap (queryBlocksInInline f) xs
  Note bs -> queryBlocksInBlocks f bs
  Span _ xs -> foldMap (queryBlocksInInline f) xs
  _ -> mempty

queryBlocksInMeta :: forall m. Monoid m => (Array Block -> m) -> Meta -> m
queryBlocksInMeta f (Meta mp) = foldMap (queryBlocksInMetaValue f) (Map.values mp)

queryBlocksInMetaValue :: forall m. Monoid m => (Array Block -> m) -> MetaValue -> m
queryBlocksInMetaValue f = case _ of
  MetaMap mp -> foldMap (queryBlocksInMetaValue f) (Map.values mp)
  MetaList vs -> foldMap (queryBlocksInMetaValue f) vs
  MetaInlines xs -> foldMap (queryBlocksInInline f) xs
  MetaBlocks bs -> queryBlocksInBlocks f bs
  _ -> mempty

queryInlinesInInlines :: forall m. Monoid m => (Array Inline -> m) -> Array Inline -> m
queryInlinesInInlines f xs = f xs <> foldMap (queryInlinesInInline f) xs

queryInlinesInInline :: forall m. Monoid m => (Array Inline -> m) -> Inline -> m
queryInlinesInInline f = case _ of
  Emph xs -> queryInlinesInInlines f xs
  Underline xs -> queryInlinesInInlines f xs
  Strong xs -> queryInlinesInInlines f xs
  Strikeout xs -> queryInlinesInInlines f xs
  Superscript xs -> queryInlinesInInlines f xs
  Subscript xs -> queryInlinesInInlines f xs
  SmallCaps xs -> queryInlinesInInlines f xs
  Quoted _ xs -> queryInlinesInInlines f xs
  Cite cs xs ->
    foldMap (\c -> queryInlinesInInlines f c.citationPrefix <> queryInlinesInInlines f c.citationSuffix) cs
      <> queryInlinesInInlines f xs
  Link _ xs _ -> queryInlinesInInlines f xs
  Image _ xs _ -> queryInlinesInInlines f xs
  Note bs -> foldMap (queryInlinesInBlock f) bs
  Span _ xs -> queryInlinesInInlines f xs
  _ -> mempty

queryInlinesInBlock :: forall m. Monoid m => (Array Inline -> m) -> Block -> m
queryInlinesInBlock f = case _ of
  Plain xs -> queryInlinesInInlines f xs
  Para xs -> queryInlinesInInlines f xs
  LineBlock xss -> foldMap (queryInlinesInInlines f) xss
  BlockQuote bs -> foldMap (queryInlinesInBlock f) bs
  OrderedList _ items -> foldMap (foldMap (queryInlinesInBlock f)) items
  BulletList items -> foldMap (foldMap (queryInlinesInBlock f)) items
  DefinitionList defs ->
    foldMap (\(Tuple term bodies) -> queryInlinesInInlines f term <> foldMap (foldMap (queryInlinesInBlock f)) bodies) defs
  Header _ _ xs -> queryInlinesInInlines f xs
  Table _ cap _ th tbs tf ->
    foldMap (queryInlinesInInlines f) cap.short <> foldMap (queryInlinesInBlock f) cap.body
      <> foldMap (\r -> foldMap (\c -> foldMap (queryInlinesInBlock f) c.blocks) r.cells) th.rows
      <> foldMap (\tb ->
          foldMap (\r -> foldMap (\c -> foldMap (queryInlinesInBlock f) c.blocks) r.cells) tb.headRows
            <> foldMap (\r -> foldMap (\c -> foldMap (queryInlinesInBlock f) c.blocks) r.cells) tb.bodyRows) tbs
      <> foldMap (\r -> foldMap (\c -> foldMap (queryInlinesInBlock f) c.blocks) r.cells) tf.rows
  Figure _ cap bs ->
    foldMap (queryInlinesInInlines f) cap.short <> foldMap (queryInlinesInBlock f) cap.body <> foldMap (queryInlinesInBlock f) bs
  Div _ bs -> foldMap (queryInlinesInBlock f) bs
  _ -> mempty

queryInlinesInMeta :: forall m. Monoid m => (Array Inline -> m) -> Meta -> m
queryInlinesInMeta f (Meta mp) = foldMap (queryInlinesInMetaValue f) (Map.values mp)

queryInlinesInMetaValue :: forall m. Monoid m => (Array Inline -> m) -> MetaValue -> m
queryInlinesInMetaValue f = case _ of
  MetaMap mp -> foldMap (queryInlinesInMetaValue f) (Map.values mp)
  MetaList vs -> foldMap (queryInlinesInMetaValue f) vs
  MetaInlines xs -> queryInlinesInInlines f xs
  MetaBlocks bs -> foldMap (queryInlinesInBlock f) bs
  _ -> mempty
