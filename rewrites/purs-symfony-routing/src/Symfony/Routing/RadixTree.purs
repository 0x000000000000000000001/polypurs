module Symfony.Routing.RadixTree
  ( IndexedRoute
  , StaticBucketEntry
  , StaticMap
  , RadixNode(..)
  , RadixStats
  , hashString
  , buildStaticMap
  , lookupStatic
  , emptyRadix
  , insertRadix
  , buildRadixTree
  , lookupRadixCandidates
  , computeRadixStats
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Int.Bits ((.&.), shl)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Symfony.Routing.Compiler (CompiledRoute)

type IndexedRoute =
  { order :: Int
  , name :: String
  , compiled :: CompiledRoute
  }

type StaticBucketEntry =
  { trimmedPath :: String
  , routes :: Array IndexedRoute
  }

type StaticMap =
  { buckets :: Array (Array StaticBucketEntry)
  , mask :: Int
  , entryCount :: Int
  , routeCount :: Int
  }

-- | Deterministic 29-bit safe string hash (identical across 32-bit JS and 64-bit Go/Rust/PHP/Python).
hashString :: String -> Int
hashString s = go 0 5381
  where
  len = CU.length s
  go i h
    | i >= len = h
    | otherwise = case CU.charAt i s of
        Just c ->
          let
            code = toCharCode c
            h' = (((h .&. 0x00FFFFFF) * 31) + code) .&. 0x1FFFFFFF
          in
            go (i + 1) h'
        Nothing -> h

nextPow2 :: Int -> Int
nextPow2 target = go 16
  where
  go p
    | p >= target = p
    | otherwise = go (p `shl` 1)

buildStaticMap :: Array StaticBucketEntry -> StaticMap
buildStaticMap entries =
  let
    n = Array.length entries
    cap = nextPow2 (n * 2)
    mask = cap - 1
    routeCount = foldl (\acc e -> acc + Array.length e.routes) 0 entries
    buckets = ST.run do
      tbl <- STArray.unsafeThaw (Array.replicate cap [])
      ST.for 0 n \i ->
        case Array.index entries i of
          Just entry -> do
            let slot = (hashString entry.trimmedPath) .&. mask
            mBucket <- STArray.peek slot tbl
            case mBucket of
              Just b -> void (STArray.poke slot (Array.snoc b entry) tbl)
              Nothing -> pure unit
          Nothing -> pure unit
      STArray.unsafeFreeze tbl
  in
    { buckets, mask, entryCount: n, routeCount }

lookupStatic :: String -> StaticMap -> Array IndexedRoute
lookupStatic key sm
  | sm.entryCount == 0 = []
  | otherwise =
      let slot = (hashString key) .&. sm.mask
      in
        case Array.index sm.buckets slot of
          Nothing -> []
          Just bucket -> findBucket 0 (Array.length bucket) bucket
  where
  findBucket i len bucket
    | i >= len = []
    | otherwise = case Array.index bucket i of
        Just entry ->
          if entry.trimmedPath == key then entry.routes
          else findBucket (i + 1) len bucket
        Nothing -> []

-- | Order-preserving compressed Radix / Prefix Tree for dynamic routes.

newtype RadixNode = RadixNode
  { edge :: String
  , firstUnit :: Int
  , routes :: Array IndexedRoute
  , children :: Array RadixNode
  , minOrder :: Int
  }

maxOrderSentinel :: Int
maxOrderSentinel = 2147483647

emptyRadix :: RadixNode
emptyRadix = RadixNode
  { edge: ""
  , firstUnit: -1
  , routes: []
  , children: []
  , minOrder: maxOrderSentinel
  }

codePointAt :: String -> Int -> Int -> Int
codePointAt s len idx =
  case CU.charAt idx s of
    Nothing -> -1
    Just c0 ->
      let u0 = toCharCode c0
      in
        if u0 >= 0xD800 && u0 <= 0xDBFF && idx + 1 < len then
          case CU.charAt (idx + 1) s of
            Just c1 ->
              let u1 = toCharCode c1
              in
                if u1 >= 0xDC00 && u1 <= 0xDFFF then
                  0x10000 + ((u0 - 0xD800) `shl` 10) + (u1 - 0xDC00)
                else u0
            Nothing -> u0
        else u0

firstCodePoint :: String -> Int
firstCodePoint s = codePointAt s (CU.length s) 0

buildRadixTree :: Array IndexedRoute -> RadixNode
buildRadixTree routes =
  foldl (\tree r -> insertRadix r.compiled.trimmedStaticPrefix r tree) emptyRadix routes

insertRadix :: String -> IndexedRoute -> RadixNode -> RadixNode
insertRadix prefix r (RadixNode node) =
  let
    newMin = min node.minOrder r.order
  in
    if prefix == "" then
      RadixNode (node { routes = Array.snoc node.routes r, minOrder = newMin })
    else
      let
        u = firstCodePoint prefix
      in
        case findChildIndex u node.children of
          Nothing ->
            let
              leaf = RadixNode
                { edge: prefix
                , firstUnit: u
                , routes: [ r ]
                , children: []
                , minOrder: r.order
                }
              children' = insertChildSorted leaf node.children
            in
              RadixNode (node { children = children', minOrder = newMin })
          Just idx ->
            case Array.index node.children idx of
              Nothing -> RadixNode node
              Just (RadixNode child) ->
                let
                  lcp = commonPrefixLen prefix child.edge
                  childLen = CU.length child.edge
                  prefLen = CU.length prefix
                  updatedChild =
                    if lcp == childLen && lcp == prefLen then
                      RadixNode (child { routes = Array.snoc child.routes r, minOrder = min child.minOrder r.order })
                    else if lcp == childLen then
                      insertRadix (CU.slice lcp prefLen prefix) r (RadixNode child)
                    else
                      let
                        sharedEdge = CU.slice 0 lcp child.edge
                        oldTail = CU.slice lcp childLen child.edge
                        oldMoved = RadixNode
                          (child { edge = oldTail, firstUnit = firstCodePoint oldTail })
                      in
                        if lcp == prefLen then
                          RadixNode
                            { edge: sharedEdge
                            , firstUnit: firstCodePoint sharedEdge
                            , routes: [ r ]
                            , children: [ oldMoved ]
                            , minOrder: min child.minOrder r.order
                            }
                        else
                          let
                            newTail = CU.slice lcp prefLen prefix
                            newLeaf = RadixNode
                              { edge: newTail
                              , firstUnit: firstCodePoint newTail
                              , routes: [ r ]
                              , children: []
                              , minOrder: r.order
                              }
                            bothChildren = insertChildSorted newLeaf [ oldMoved ]
                          in
                            RadixNode
                              { edge: sharedEdge
                              , firstUnit: firstCodePoint sharedEdge
                              , routes: []
                              , children: bothChildren
                              , minOrder: min child.minOrder r.order
                              }
                  children' = case Array.updateAt idx updatedChild node.children of
                    Just arr -> arr
                    Nothing -> node.children
                in
                  RadixNode (node { children = children', minOrder = newMin })

-- | Binary search child by firstUnit.
findChildIndex :: Int -> Array RadixNode -> Maybe Int
findChildIndex target children = go 0 (Array.length children - 1)
  where
  go lo hi
    | lo > hi = Nothing
    | otherwise =
        let mid = (lo + hi) / 2
        in
          case Array.index children mid of
            Nothing -> Nothing
            Just (RadixNode c) ->
              if c.firstUnit == target then Just mid
              else if target < c.firstUnit then go lo (mid - 1)
              else go (mid + 1) hi

insertChildSorted :: RadixNode -> Array RadixNode -> Array RadixNode
insertChildSorted newNode@(RadixNode nn) children =
  let
    len = Array.length children
    pos = findInsertPos 0 len
  in
    case Array.insertAt pos newNode children of
      Just arr -> arr
      Nothing -> Array.snoc children newNode
  where
  findInsertPos i len
    | i >= len = len
    | otherwise = case Array.index children i of
        Just (RadixNode c) ->
          if nn.firstUnit < c.firstUnit then i
          else findInsertPos (i + 1) len
        Nothing -> len

-- | Computes longest common prefix length in CodeUnits without splitting a UTF-16 surrogate pair.
commonPrefixLen :: String -> String -> Int
commonPrefixLen a b =
  let
    lim = min (CU.length a) (CU.length b)
    raw = scan 0 lim
  in
    if raw > 0 then
      case CU.charAt (raw - 1) a of
        Just prev ->
          let pCode = toCharCode prev
          in
            if pCode >= 0xD800 && pCode <= 0xDBFF then
              let
                aLow = case CU.charAt raw a of
                  Just c -> let cc = toCharCode c in cc >= 0xDC00 && cc <= 0xDFFF
                  Nothing -> false
                bLow = case CU.charAt raw b of
                  Just c -> let cc = toCharCode c in cc >= 0xDC00 && cc <= 0xDFFF
                  Nothing -> false
              in
                if aLow || bLow then raw - 1 else raw
            else raw
        Nothing -> raw
    else raw
  where
  scan i lim
    | i >= lim = i
    | otherwise = case CU.charAt i a, CU.charAt i b of
        Just ca, Just cb | ca == cb -> scan (i + 1) lim
        _, _ -> i

-- | Zero-allocation slice prefix check: does haystack[offset..] start with needle?
matchesEdgeAt :: String -> Int -> Int -> String -> Boolean
matchesEdgeAt haystack hayLen offset needle =
  let nLen = CU.length needle
  in
    if offset + nLen > hayLen then false
    else go 0 nLen
  where
  go j nLen
    | j >= nLen = true
    | otherwise = case CU.charAt (offset + j) haystack, CU.charAt j needle of
        Just ch, Just cn | ch == cn -> go (j + 1) nLen
        _, _ -> false

-- | Descends the compressed radix tree in O(path_len) with zero ST/closure allocation
-- | and returns all matching-prefix dynamic candidate routes merged in exact ascending
-- | Symfony priority/declaration order.
lookupRadixCandidates :: String -> RadixNode -> Array IndexedRoute
lookupRadixCandidates trimmedPath root = descend 0 root []
  where
  pLen = CU.length trimmedPath
  descend offset (RadixNode node) acc =
    let
      acc1 =
        if Array.null node.routes then acc
        else if Array.null acc then node.routes
        else mergeTwo acc node.routes
    in
      if offset >= pLen || Array.null node.children then acc1
      else
        let cp = codePointAt trimmedPath pLen offset
        in
          if cp < 0 then acc1
          else
            case findChildIndex cp node.children of
              Nothing -> acc1
              Just idx ->
                case Array.index node.children idx of
                  Just child@(RadixNode ch) ->
                    if matchesEdgeAt trimmedPath pLen offset ch.edge then
                      descend (offset + CU.length ch.edge) child acc1
                    else acc1
                  Nothing -> acc1

mergeTwo :: Array IndexedRoute -> Array IndexedRoute -> Array IndexedRoute
mergeTwo a b = ST.run do
  out <- STArray.new
  let na = Array.length a
  let nb = Array.length b
  iRef <- STRef.new 0
  jRef <- STRef.new 0
  ST.while
    (do
      i <- STRef.read iRef
      j <- STRef.read jRef
      pure (i < na || j < nb))
    do
      i <- STRef.read iRef
      j <- STRef.read jRef
      if i >= na then
        case Array.index b j of
          Just rb -> do
            void (STArray.push rb out)
            void (STRef.write (j + 1) jRef)
          Nothing -> void (STRef.write nb jRef)
      else if j >= nb then
        case Array.index a i of
          Just ra -> do
            void (STArray.push ra out)
            void (STRef.write (i + 1) iRef)
          Nothing -> void (STRef.write na iRef)
      else
        case Array.index a i, Array.index b j of
          Just ra, Just rb ->
            if ra.order <= rb.order then do
              void (STArray.push ra out)
              void (STRef.write (i + 1) iRef)
            else do
              void (STArray.push rb out)
              void (STRef.write (j + 1) jRef)
          _, _ -> do
            void (STRef.write na iRef)
            void (STRef.write nb jRef)
  STArray.unsafeFreeze out

type RadixStats =
  { nodeCount :: Int
  , leafCount :: Int
  , maxDepth :: Int
  , dynamicRouteCount :: Int
  }

computeRadixStats :: RadixNode -> RadixStats
computeRadixStats root = go 0 root
  where
  go depth (RadixNode n) =
    let
      isLeaf = Array.null n.children
      self =
        { nodeCount: 1
        , leafCount: if isLeaf then 1 else 0
        , maxDepth: depth
        , dynamicRouteCount: Array.length n.routes
        }
    in
      foldl
        (\acc ch ->
          let cs = go (depth + 1) ch
          in
            { nodeCount: acc.nodeCount + cs.nodeCount
            , leafCount: acc.leafCount + cs.leafCount
            , maxDepth: max acc.maxDepth cs.maxDepth
            , dynamicRouteCount: acc.dynamicRouteCount + cs.dynamicRouteCount
            }
        )
        self
        n.children
