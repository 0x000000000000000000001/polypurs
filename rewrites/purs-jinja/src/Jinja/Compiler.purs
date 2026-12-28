module Jinja.Compiler
  ( compileEnv
  , compileSingle
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Jinja.Ast (CompiledEnv, CompiledTemplate, Node(..), Template)
import Jinja.Lexer (lexTemplate)
import Jinja.Parser (parseTemplate)
import Partial.Unsafe (unsafePartial)

compileSingle :: Boolean -> String -> Either String CompiledEnv
compileSingle autoescape src =
  compileEnv autoescape (Map.singleton "__main__" src)

-- | Pre-compile all templates in a template map ONCE:
-- | 1. Lex and parse every template
-- | 2. Coalesce adjacent static text chunks
-- | 3. Pre-resolve {% extends %} inheritance chains and block override stacks (for O(1) super())
compileEnv :: Boolean -> Map String String -> Either String CompiledEnv
compileEnv autoescape sources = do
  let entries = Map.toUnfoldable sources :: Array (Tuple String String)
  parsedMap <- parseAll entries
  compiledMap <- compileAll parsedMap entries
  Right { autoescape, templates: compiledMap }

parseAll :: Array (Tuple String String) -> Either String (Map String Template)
parseAll entries = Array.foldM step Map.empty entries
  where
  step acc (Tuple name src) = do
    toks <- lexTemplate src
    tpl <- parseTemplate name toks
    let optNodes = coalesceNodes tpl.nodes
    let optBlocks = map coalesceNodes tpl.blocks
    let optMacros = map (\m -> m { body = coalesceNodes m.body }) tpl.macros
    Right (Map.insert name (tpl { nodes = optNodes, blocks = optBlocks, macros = optMacros }) acc)

compileAll :: Map String Template -> Array (Tuple String String) -> Either String (Map String CompiledTemplate)
compileAll parsedMap entries = Array.foldM step Map.empty entries
  where
  step acc (Tuple name _) = do
    ct <- resolveInheritance parsedMap name
    Right (Map.insert name ct acc)

-- | Resolve inheritance chain [child, parent, ..., root] into a CompiledTemplate.
resolveInheritance :: Map String Template -> String -> Either String CompiledTemplate
resolveInheritance parsedMap startName = do
  chain <- buildChain parsedMap startName
  let chainLen = Array.length chain
  let root = unsafePartial (Array.unsafeIndex chain (chainLen - 1))
  -- Build block chains ordered from most-specific (child) to least-specific (root).
  let
    blockChains = Array.foldl addTplBlocks Map.empty chain
    addTplBlocks m tpl =
      let pairs = Map.toUnfoldable tpl.blocks :: Array (Tuple String (Array Node))
      in Array.foldl (\acc (Tuple bname body) ->
           case Map.lookup bname acc of
             Nothing -> Map.insert bname [ body ] acc
             Just existing -> Map.insert bname (Array.snoc existing body) acc
         ) m pairs
  -- Collect macros from root down to child (so child macros override parent macros).
  let
    macros =
      ST.run do
        arr <- STArray.new
        ST.for 0 chainLen \i -> do
          let tpl = unsafePartial (Array.unsafeIndex chain (chainLen - 1 - i))
          let mlen = Array.length tpl.macros
          ST.for 0 mlen \j ->
            void (STArray.push (unsafePartial (Array.unsafeIndex tpl.macros j)) arr)
        STArray.unsafeFreeze arr
  -- Collect top-level {% set %} statements from child templates (parent down to child)
  -- so child variables are bound before the base template renders.
  let
    preamble =
      ST.run do
        arr <- STArray.new
        when (chainLen > 1) do
          ST.for 1 chainLen \step -> do
            let tpl = unsafePartial (Array.unsafeIndex chain (chainLen - 1 - step))
            let nlen = Array.length tpl.nodes
            ST.for 0 nlen \j ->
              case unsafePartial (Array.unsafeIndex tpl.nodes j) of
                n@(NSet _ _) -> void (STArray.push n arr)
                n@(NSetBlock _ _) -> void (STArray.push n arr)
                _ -> pure unit
        STArray.unsafeFreeze arr
  Right
    { name: startName
    , preamble
    , rootNodes: root.nodes
    , blockChains
    , macros
    }

buildChain :: Map String Template -> String -> Either String (Array Template)
buildChain parsedMap startName =
  tailRec go { cur: startName, depth: 0, acc: [] }
  where
  go { cur, depth, acc }
    | depth > 32 = Done (Left ("Template inheritance cycle detected at '" <> cur <> "'"))
    | otherwise =
        case Map.lookup cur parsedMap of
          Nothing -> Done (Left ("Template not found: '" <> cur <> "'"))
          Just tpl ->
            let acc' = Array.snoc acc tpl
            in case tpl.extends of
              Nothing -> Done (Right acc')
              Just parent -> Loop { cur: parent, depth: depth + 1, acc: acc' }

-- | Merge adjacent NText nodes recursively to minimize runtime output pushes.
coalesceNodes :: Array Node -> Array Node
coalesceNodes nodes =
  let len = Array.length nodes
  in
    ST.run do
      out <- STArray.new
      pendingRef <- STRef.new ""
      let
        flushPending = do
          p <- STRef.read pendingRef
          when (p /= "") do
            _ <- STArray.push (NText p) out
            void (STRef.write "" pendingRef)
      ST.for 0 len \i ->
        case unsafePartial (Array.unsafeIndex nodes i) of
          NText s ->
            when (s /= "") (void (STRef.modify (_ <> s) pendingRef))
          other -> do
            flushPending
            let
              opt = case other of
                NIf branches elseBody ->
                  NIf (map (\(Tuple c b) -> Tuple c (coalesceNodes b)) branches) (coalesceNodes elseBody)
                NFor ts iter flt body elseBody ->
                  NFor ts iter flt (coalesceNodes body) (coalesceNodes elseBody)
                NSetBlock k body ->
                  NSetBlock k (coalesceNodes body)
                NBlock bname body ->
                  NBlock bname (coalesceNodes body)
                NMacro m ->
                  NMacro (m { body = coalesceNodes m.body })
                NCall callee args body ->
                  NCall callee args (coalesceNodes body)
                _ -> other
            void (STArray.push opt out)
      flushPending
      STArray.unsafeFreeze out
