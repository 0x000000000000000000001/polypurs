module Symfony.Routing.Matcher
  ( CompiledRouter
  , RouterStats
  , compileRouter
  , matchPath
  , matchPathRedirectable
  , routerStats
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Int.Bits ((.&.), shl)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Symfony.Routing.Compiler (CompiledRoute, CompiledToken(..), compileRoute)
import Symfony.Routing.Encoding (bytesToAsciiSafePrefix, codePointsToString, endsWithDoubleSlashBytes, hasDotSegment, hasDotSegmentBytes, isValidUtf8Bytes, rawUrlDecodeBytes, sanitizeLeadingDoubleSlash, stringToCodePoints, stringToUtf8Bytes, trimTrailingSlashesBytes, utf8BytesToString)
import Symfony.Routing.RadixTree (IndexedRoute, RadixNode, RadixStats, StaticBucketEntry, StaticMap, buildStaticMap, computeRadixStats, emptyRadix, hashString, insertRadix, lookupRadixCandidates, lookupStatic)
import Symfony.Routing.Regex (fastMatcherKindName, matchAt, matchPossessiveSingle)
import Symfony.Routing.Types (CompileError, MatchResult(..), RequestContext, RouteCollection, RouteEntry, RouteMatch, allRoutes, lookupAssoc, removeAssoc, setAssoc, trimTrailingSlashes)

type CompiledRouter =
  { collection :: RouteCollection
  , compiledByName :: Array (Tuple String CompiledRoute)
  , staticMap :: StaticMap
  , radixTree :: RadixNode
  , matchHost :: Boolean
  , totalRoutes :: Int
  }

type RouterStats =
  { totalRoutes :: Int
  , staticRouteCount :: Int
  , staticBucketCount :: Int
  , dynamicRouteCount :: Int
  , radixStats :: RadixStats
  , fastMatcherCount :: Int
  , generalRegexCount :: Int
  }

-- | Compiles a RouteCollection into a Static Fast-Map + Order-Preserving Radix Tree.
-- | Implements Symfony CompiledUrlMatcherDumper::groupStaticRoutes shadowing rule so
-- | static fast-map dispatch never violates route declaration/priority order.
compileRouter :: RouteCollection -> Either CompileError CompiledRouter
compileRouter col =
  let entries = allRoutes col
  in
    case compileAllEntries entries of
      Left err -> Left err
      Right compiledEntries ->
        let
          matchHost = Array.any (\ir -> ir.compiled.route.host /= "") compiledEntries
          partitioned = partitionStaticDynamic compiledEntries
          staticMap = buildStaticMap partitioned.staticEntries
          radixTree = partitioned.radixTree
          compiledByName = map (\ir -> Tuple ir.name ir.compiled) compiledEntries
        in
          Right
            { collection: col
            , compiledByName
            , staticMap
            , radixTree
            , matchHost
            , totalRoutes: Array.length compiledEntries
            }

compileAllEntries :: Array RouteEntry -> Either CompileError (Array IndexedRoute)
compileAllEntries entries = ST.run do
  out <- STArray.new
  let n = Array.length entries
  idxRef <- STRef.new 0
  errRef <- STRef.new Nothing
  ST.while
    (do
      idx <- STRef.read idxRef
      mErr <- STRef.read errRef
      pure (idx < n && case mErr of
        Nothing -> true
        Just _ -> false))
    do
      idx <- STRef.read idxRef
      case Array.index entries idx of
        Nothing -> void (STRef.write n idxRef)
        Just e ->
          case compileRoute e.route of
            Left err -> void (STRef.write (Just err) errRef)
            Right cr -> do
              void (STArray.push { order: idx, name: e.name, compiled: cr } out)
              void (STRef.write (idx + 1) idxRef)
  mErr <- STRef.read errRef
  case mErr of
    Just err -> pure (Left err)
    Nothing -> do
      arr <- STArray.unsafeFreeze out
      pure (Right arr)

nextPow2 :: Int -> Int
nextPow2 target = go 16
  where
  go p
    | p >= target = p
    | otherwise = go (p `shl` 1)

partitionStaticDynamic
  :: Array IndexedRoute
  -> { staticEntries :: Array StaticBucketEntry, radixTree :: RadixNode }
partitionStaticDynamic allIndexed = ST.run do
  let total = Array.length allIndexed
  let cap = nextPow2 (total * 2)
  let mask = cap - 1
  bucketIdxTbl <- STArray.unsafeThaw (Array.replicate cap [])
  staticBuckets <- STArray.new
  dynRadixRef <- STRef.new emptyRadix
  ST.for 0 total \i ->
    case Array.index allIndexed i of
      Nothing -> pure unit
      Just ir ->
        let cr = ir.compiled
        in
          if cr.isStatic then do
            let p = cr.route.path
            let url = if cr.hasTrailingSlash then CU.slice 0 (CU.length p - 1) p else p
            dynRadix <- STRef.read dynRadixRef
            let dynCandidates = lookupRadixCandidates url dynRadix
            let shadowed = isShadowedByDynamic url cr dynCandidates
            if shadowed then
              void (STRef.write (insertRadix cr.trimmedStaticPrefix ir dynRadix) dynRadixRef)
            else do
              let slot = (hashString url) .&. mask
              mChain <- STArray.peek slot bucketIdxTbl
              let chain = case mChain of
                    Just ch -> ch
                    Nothing -> []
              case lookupAssoc url chain of
                Just bIdx -> do
                  mBucket <- STArray.peek bIdx staticBuckets
                  case mBucket of
                    Just b -> void (STArray.poke bIdx (b { routes = Array.snoc b.routes ir }) staticBuckets)
                    Nothing -> pure unit
                Nothing -> do
                  bIdx <- STArray.length staticBuckets
                  void (STArray.push { trimmedPath: url, routes: [ ir ] } staticBuckets)
                  void (STArray.poke slot (Array.snoc chain (Tuple url bIdx)) bucketIdxTbl)
          else
            void (STRef.modify (insertRadix cr.trimmedStaticPrefix ir) dynRadixRef)
  entries <- STArray.unsafeFreeze staticBuckets
  radixTree <- STRef.read dynRadixRef
  pure { staticEntries: entries, radixTree }

-- | Checks whether any earlier dynamic route could match `url` or `url <> "/"` with a compatible host.
isShadowedByDynamic :: String -> CompiledRoute -> Array IndexedRoute -> Boolean
isShadowedByDynamic url staticCr dynRoutes = go 0
  where
  len = Array.length dynRoutes
  urlSlash = url <> "/"
  go i
    | i >= len = false
    | otherwise = case Array.index dynRoutes i of
        Nothing -> false
        Just dynIr ->
          let
            dynCr = dynIr.compiled
            pref = dynCr.trimmedStaticPrefix
            prefixOk = pref == "" || startsWithCU url pref
            pathShadow = prefixOk && (matchesPathTokens dynCr url || matchesPathTokens dynCr urlSlash)
            hostShadow = hostsCompatible staticCr dynCr
          in
            if pathShadow && hostShadow then true
            else go (i + 1)

hostsCompatible :: CompiledRoute -> CompiledRoute -> Boolean
hostsCompatible staticCr dynCr =
  if dynCr.route.host == "" || staticCr.route.host == "" then true
  else if not staticCr.isHostStatic then true
  else case staticCr.staticHostLower of
    Nothing -> true
    Just sh ->
      case matchHostRoute dynCr sh of
        Just _ -> true
        Nothing -> false

startsWithCU :: String -> String -> Boolean
startsWithCU haystack prefix =
  let
    pLen = CU.length prefix
    hLen = CU.length haystack
  in
    if pLen > hLen then false
    else go 0 pLen
  where
  go i pLen
    | i >= pLen = true
    | otherwise = case CU.charAt i haystack, CU.charAt i prefix of
        Just ch, Just cp | ch == cp -> go (i + 1) pLen
        _, _ -> false

-- | Non-redirectable match (Symfony CompiledUrlMatcher::match).
matchPath :: CompiledRouter -> RequestContext -> String -> MatchResult
matchPath router ctx rawPath = matchInternal router ctx rawPath false

-- | Redirectable match (Symfony RedirectableCompiledUrlMatcher::match).
matchPathRedirectable :: CompiledRouter -> RequestContext -> String -> MatchResult
matchPathRedirectable router ctx rawPath = matchInternal router ctx rawPath true

data DoMatchOutcome
  = DmMatched RouteMatch
  | DmTrailingSlashRedirect (Array String) -- trailingSlashSchemes
  | DmFailed
      { allow :: Array String
      , allowSchemes :: Array String
      , isRoot :: Boolean
      }

matchInternal :: CompiledRouter -> RequestContext -> String -> Boolean -> MatchResult
matchInternal router ctx rawPath redirectable =
  case doMatch router ctx rawPath redirectable of
    DmMatched rm -> Matched rm
    DmFailed f ->
      if not (Array.null f.allow) then
        MethodNotAllowed f.allow
      else if not redirectable then
        if f.isRoot && Array.null f.allowSchemes then NoConfiguration
        else ResourceNotFound rawPath
      else if ctx.method /= "GET" && ctx.method /= "HEAD" then
        if f.isRoot && Array.null f.allowSchemes then NoConfiguration
        else ResourceNotFound rawPath
      else if not (Array.null f.allowSchemes) then
        trySchemeRedirect router ctx rawPath f.allowSchemes
      else
        tryTrailingSlashRedirect router ctx rawPath []
    DmTrailingSlashRedirect tsSchemes ->
      if not redirectable || (ctx.method /= "GET" && ctx.method /= "HEAD") then
        ResourceNotFound rawPath
      else
        tryTrailingSlashRedirect router ctx rawPath tsSchemes

tryTrailingSlashRedirect :: CompiledRouter -> RequestContext -> String -> Array String -> MatchResult
tryTrailingSlashRedirect router ctx rawPath fallbackSchemes =
  let
    trimmedRaw = trimTrailingSlashes rawPath
  in
    if trimmedRaw == "" then
      if not (Array.null fallbackSchemes) then
        trySchemeRedirect router ctx rawPath fallbackSchemes
      else
        if rawPath == "" || rawUrlDecodeBytes rawPath == [ 47 ] then NoConfiguration
        else ResourceNotFound rawPath
    else
      let
        altPath = if trimmedRaw == rawPath then rawPath <> "/" else trimmedRaw
      in
        case doMatch router ctx altPath true of
          DmMatched rm ->
            Redirected
              { path: sanitizeLeadingDoubleSlash altPath
              , routeName: rm.routeName
              , scheme: Nothing
              , schemeRedirect: false
              , params: rm.params
              , mapping: rm.mapping
              }
          DmTrailingSlashRedirect newTsSchemes ->
            if not (Array.null newTsSchemes) then
              trySchemeRedirect router ctx altPath newTsSchemes
            else if not (Array.null fallbackSchemes) then
              trySchemeRedirect router ctx rawPath fallbackSchemes
            else
              ResourceNotFound altPath
          DmFailed f ->
            if not (Array.null f.allowSchemes) then
              trySchemeRedirect router ctx altPath f.allowSchemes
            else if not (Array.null fallbackSchemes) then
              trySchemeRedirect router ctx rawPath fallbackSchemes
            else
              ResourceNotFound altPath

trySchemeRedirect :: CompiledRouter -> RequestContext -> String -> Array String -> MatchResult
trySchemeRedirect router ctx targetPath schemes =
  case Array.index schemes 0 of
    Nothing -> ResourceNotFound targetPath
    Just targetScheme ->
      let ctx' = ctx { scheme = targetScheme }
      in
        case doMatch router ctx' targetPath false of
          DmMatched rm ->
            Redirected
              { path: sanitizeLeadingDoubleSlash targetPath
              , routeName: rm.routeName
              , scheme: Just targetScheme
              , schemeRedirect: true
              , params: rm.params
              , mapping: rm.mapping
              }
          _ -> ResourceNotFound targetPath

-- | Core single-pass matching engine (Symfony CompiledUrlMatcherTrait::doMatch).
doMatch :: CompiledRouter -> RequestContext -> String -> Boolean -> DoMatchOutcome
doMatch router ctx rawPath redirectable =
  case CU.indexOf (Pattern "%") rawPath of
    Nothing ->
      let pathinfo = if rawPath == "" then "/" else rawPath
      in doMatchValidUtf8 router ctx pathinfo redirectable
    Just _ ->
      let
        decoded0 = rawUrlDecodeBytes rawPath
        pathBytes = if Array.null decoded0 then [ 47 ] else decoded0
      in
        if isValidUtf8Bytes pathBytes then
          doMatchValidUtf8 router ctx (utf8BytesToString pathBytes) redirectable
        else
          doMatchInvalidUtf8Bytes router ctx pathBytes redirectable

doMatchValidUtf8 :: CompiledRouter -> RequestContext -> String -> Boolean -> DoMatchOutcome
doMatchValidUtf8 router ctx pathinfo redirectable =
  if hasDotSegment pathinfo then
    DmFailed { allow: [], allowSchemes: [], isRoot: false }
  else
    let
      trimmed0 = trimTrailingSlashes pathinfo
      trimmedPathinfo = if trimmed0 == "" then "/" else trimmed0
      requestMethod = ctx.method
      canonicalMethod = if requestMethod == "HEAD" then "GET" else requestMethod
      supportsRedirections = canonicalMethod == "GET" && redirectable
      endsWithDoubleSlash = endsWithStr pathinfo "//"
      staticCandidates =
        if trimmedPathinfo /= pathinfo && endsWithDoubleSlash then []
        else lookupStatic trimmedPathinfo router.staticMap
    in
      case evalStaticCandidates staticCandidates pathinfo trimmedPathinfo ctx canonicalMethod requestMethod supportsRedirections [] [] of
        StepMatched rm -> DmMatched rm
        StepTrailingSlashBail tsSchemes -> DmTrailingSlashRedirect tsSchemes
        StepContinue st ->
          let
            dynCandidates = lookupRadixCandidates trimmedPathinfo router.radixTree
          in
            case evalDynamicCandidates dynCandidates pathinfo trimmedPathinfo endsWithDoubleSlash ctx canonicalMethod requestMethod supportsRedirections st.allow st.allowSchemes of
              StepMatched rm -> DmMatched rm
              StepTrailingSlashBail tsSchemes -> DmTrailingSlashRedirect tsSchemes
              StepContinue st2 ->
                DmFailed
                  { allow: st2.allow
                  , allowSchemes: st2.allowSchemes
                  , isRoot: pathinfo == "/"
                  }

doMatchInvalidUtf8Bytes :: CompiledRouter -> RequestContext -> Array Int -> Boolean -> DoMatchOutcome
doMatchInvalidUtf8Bytes router ctx pathBytes redirectable =
  if hasDotSegmentBytes pathBytes then
    DmFailed { allow: [], allowSchemes: [], isRoot: false }
  else
    let
      trimmed0 = trimTrailingSlashesBytes pathBytes
      trimmedBytes = if Array.null trimmed0 then [ 47 ] else trimmed0
      requestMethod = ctx.method
      canonicalMethod = if requestMethod == "HEAD" then "GET" else requestMethod
      supportsRedirections = canonicalMethod == "GET" && redirectable
      endsWithDoubleSlash = endsWithDoubleSlashBytes pathBytes
      radixKey = bytesToAsciiSafePrefix trimmedBytes
      dynCandidates = lookupRadixCandidates radixKey router.radixTree
    in
      case evalDynamicCandidatesBytes dynCandidates pathBytes trimmedBytes endsWithDoubleSlash ctx canonicalMethod requestMethod supportsRedirections [] [] of
        StepMatched rm -> DmMatched rm
        StepTrailingSlashBail tsSchemes -> DmTrailingSlashRedirect tsSchemes
        StepContinue st2 ->
          DmFailed
            { allow: st2.allow
            , allowSchemes: st2.allowSchemes
            , isRoot: pathBytes == [ 47 ]
            }

data EvalStep
  = StepMatched RouteMatch
  | StepTrailingSlashBail (Array String)
  | StepContinue { allow :: Array String, allowSchemes :: Array String }

evalStaticCandidates
  :: Array IndexedRoute
  -> String
  -> String
  -> RequestContext
  -> String
  -> String
  -> Boolean
  -> Array String
  -> Array String
  -> EvalStep
evalStaticCandidates candidates pathinfo trimmedPathinfo ctx canonicalMethod requestMethod supportsRedirections allow0 schemes0 =
  go 0 allow0 schemes0
  where
  len = Array.length candidates
  go i allow allowSchemes
    | i >= len = StepContinue { allow, allowSchemes }
    | otherwise = case Array.index candidates i of
        Nothing -> StepContinue { allow, allowSchemes }
        Just ir ->
          let
            cr = ir.compiled
            r = cr.route
          in
            case matchHostRoute cr ctx.host of
              Nothing -> go (i + 1) allow allowSchemes
              Just hostCaptures ->
                let
                  slashMismatch = pathinfo /= "/" && cr.hasTrailingSlash == (trimmedPathinfo == pathinfo)
                in
                  if slashMismatch then
                    if supportsRedirections && (Array.null r.methods || Array.elem "GET" r.methods) then
                      StepTrailingSlashBail allowSchemes
                    else
                      go (i + 1) allow allowSchemes
                  else
                    let
                      hasReqScheme = Array.null r.schemes || Array.elem ctx.scheme r.schemes
                      methodAllowed =
                        Array.null r.methods
                          || Array.elem canonicalMethod r.methods
                          || Array.elem requestMethod r.methods
                    in
                      if hasReqScheme && not methodAllowed then
                        go (i + 1) (appendUnique allow r.methods) allowSchemes
                      else if not hasReqScheme then
                        go (i + 1) allow (appendUnique allowSchemes r.schemes)
                      else
                        StepMatched (buildRouteMatch ir.name cr [] hostCaptures)

evalDynamicCandidates
  :: Array IndexedRoute
  -> String
  -> String
  -> Boolean
  -> RequestContext
  -> String
  -> String
  -> Boolean
  -> Array String
  -> Array String
  -> EvalStep
evalDynamicCandidates candidates pathinfo trimmedPathinfo endsWithDoubleSlash ctx canonicalMethod requestMethod supportsRedirections allow0 schemes0 =
  go 0 allow0 schemes0
  where
  len = Array.length candidates
  go i allow allowSchemes
    | i >= len = StepContinue { allow, allowSchemes }
    | otherwise = case Array.index candidates i of
        Nothing -> StepContinue { allow, allowSchemes }
        Just ir ->
          let
            cr = ir.compiled
            r = cr.route
          in
            case matchPathCaptures cr pathinfo true of
              Nothing -> go (i + 1) allow allowSchemes
              Just pathCaptures0 ->
                case matchHostRoute cr ctx.host of
                  Nothing -> go (i + 1) allow allowSchemes
                  Just hostCaptures ->
                    let
                      -- Symfony trailing-var / trailing-slash disambiguation
                      initHasTrailingVar = trimmedPathinfo /= pathinfo && cr.hasTrailingVar
                      lastVarVal = getLastPathVarValue cr.pathVariables pathCaptures0
                      lastVarDoesNotEndWithSlash = case lastVarVal of
                        Nothing -> true
                        Just s ->
                          let slen = CU.length s
                          in slen > 0 && CU.slice (slen - 1) slen s /= "/"
                      adjusted =
                        if initHasTrailingVar && not endsWithDoubleSlash && (cr.hasTrailingSlash || lastVarDoesNotEndWithSlash) then
                          case matchPathCaptures cr trimmedPathinfo true of
                            Just trimmedCaptures ->
                              if cr.hasTrailingSlash then
                                { captures: trimmedCaptures, hasTrailingVar: initHasTrailingVar }
                              else
                                { captures: pathCaptures0, hasTrailingVar: false }
                            Nothing ->
                              { captures: pathCaptures0, hasTrailingVar: initHasTrailingVar }
                        else
                          { captures: pathCaptures0, hasTrailingVar: initHasTrailingVar }
                      slashMismatch =
                        pathinfo /= "/"
                          && not adjusted.hasTrailingVar
                          && cr.hasTrailingSlash == (trimmedPathinfo == pathinfo)
                    in
                      if slashMismatch then
                        if supportsRedirections && trimmedPathinfo /= "/" && (Array.null r.methods || Array.elem "GET" r.methods) then
                          StepTrailingSlashBail allowSchemes
                        else
                          go (i + 1) allow allowSchemes
                      else
                        let
                          hasReqScheme = Array.null r.schemes || Array.elem ctx.scheme r.schemes
                          methodAllowed =
                            Array.null r.methods
                              || Array.elem canonicalMethod r.methods
                              || Array.elem requestMethod r.methods
                        in
                          if not hasReqScheme then
                            go (i + 1) allow (appendUnique allowSchemes r.schemes)
                          else if not methodAllowed then
                            go (i + 1) (appendUnique allow r.methods) allowSchemes
                          else
                            StepMatched (buildRouteMatch ir.name cr adjusted.captures hostCaptures)

evalDynamicCandidatesBytes
  :: Array IndexedRoute
  -> Array Int
  -> Array Int
  -> Boolean
  -> RequestContext
  -> String
  -> String
  -> Boolean
  -> Array String
  -> Array String
  -> EvalStep
evalDynamicCandidatesBytes candidates pathBytes trimmedBytes endsWithDoubleSlash ctx canonicalMethod requestMethod supportsRedirections allow0 schemes0 =
  go 0 allow0 schemes0
  where
  len = Array.length candidates
  isRoot = pathBytes == [ 47 ]
  trimmedIsRoot = trimmedBytes == [ 47 ]
  trimmedSame = Array.length trimmedBytes == Array.length pathBytes
  go i allow allowSchemes
    | i >= len = StepContinue { allow, allowSchemes }
    | otherwise = case Array.index candidates i of
        Nothing -> StepContinue { allow, allowSchemes }
        Just ir ->
          let
            cr = ir.compiled
            r = cr.route
          in
            -- PCRE /u rejects invalid UTF-8 inputs unconditionally
            if r.utf8 then go (i + 1) allow allowSchemes
            else
              case matchPathCapturesBytes cr pathBytes true of
                Nothing -> go (i + 1) allow allowSchemes
                Just pathCaptures0 ->
                  case matchHostRoute cr ctx.host of
                    Nothing -> go (i + 1) allow allowSchemes
                    Just hostCaptures ->
                      let
                        initHasTrailingVar = not trimmedSame && cr.hasTrailingVar
                        lastVarVal = getLastPathVarValue cr.pathVariables pathCaptures0
                        lastVarDoesNotEndWithSlash = case lastVarVal of
                          Nothing -> true
                          Just s ->
                            let slen = CU.length s
                            in slen > 0 && CU.slice (slen - 1) slen s /= "/"
                        adjusted =
                          if initHasTrailingVar && not endsWithDoubleSlash && (cr.hasTrailingSlash || lastVarDoesNotEndWithSlash) then
                            case matchPathCapturesBytes cr trimmedBytes true of
                              Just trimmedCaptures ->
                                if cr.hasTrailingSlash then
                                  { captures: trimmedCaptures, hasTrailingVar: initHasTrailingVar }
                                else
                                  { captures: pathCaptures0, hasTrailingVar: false }
                              Nothing ->
                                { captures: pathCaptures0, hasTrailingVar: initHasTrailingVar }
                          else
                            { captures: pathCaptures0, hasTrailingVar: initHasTrailingVar }
                        slashMismatch =
                          not isRoot
                            && not adjusted.hasTrailingVar
                            && cr.hasTrailingSlash == trimmedSame
                      in
                        if slashMismatch then
                          if supportsRedirections && not trimmedIsRoot && (Array.null r.methods || Array.elem "GET" r.methods) then
                            StepTrailingSlashBail allowSchemes
                          else
                            go (i + 1) allow allowSchemes
                        else
                          let
                            hasReqScheme = Array.null r.schemes || Array.elem ctx.scheme r.schemes
                            methodAllowed =
                              Array.null r.methods
                                || Array.elem canonicalMethod r.methods
                                || Array.elem requestMethod r.methods
                          in
                            if not hasReqScheme then
                              go (i + 1) allow (appendUnique allowSchemes r.schemes)
                            else if not methodAllowed then
                              go (i + 1) (appendUnique allow r.methods) allowSchemes
                            else
                              StepMatched (buildRouteMatch ir.name cr adjusted.captures hostCaptures)

matchPathCapturesBytes :: CompiledRoute -> Array Int -> Boolean -> Maybe (Array (Tuple String String))
matchPathCapturesBytes cr rawBytes allowOptTrailingSlash =
  let
    tokens =
      if allowOptTrailingSlash && cr.hasTrailingSlash then
        stripFinalSlashFromTokens cr.forwardTokens
      else
        cr.forwardTokens
  in
    matchTokenSequence tokens cr.firstOptional allowOptTrailingSlash false false rawBytes

getLastPathVarValue :: Array String -> Array (Tuple String String) -> Maybe String
getLastPathVarValue pathVars captures =
  case Array.last pathVars of
    Nothing -> Nothing
    Just lastName -> lookupAssoc lastName captures

buildRouteMatch :: String -> CompiledRoute -> Array (Tuple String String) -> Array (Tuple String String) -> RouteMatch
buildRouteMatch rawName cr pathCaptures hostCaptures =
  let
    r = cr.route
    canonInfo = case lookupAssoc "_canonical_route" r.defaults of
      Just (Just canon) -> { name: canon, defs: removeAssoc "_canonical_route" r.defaults }
      _ -> { name: rawName, defs: r.defaults }
    withPath = foldl
      (\acc (Tuple k v) -> if k == "_route" then acc else setAssoc k (Just v) acc)
      canonInfo.defs
      pathCaptures
    withHost = foldl
      (\acc (Tuple k v) -> if k == "_route" then acc else setAssoc k (Just v) acc)
      withPath
      hostCaptures
  in
    { routeName: canonInfo.name
    , params: withHost
    , mapping: r.mapping
    }

matchHostRoute :: CompiledRoute -> String -> Maybe (Array (Tuple String String))
matchHostRoute cr hostLower =
  if cr.route.host == "" then Just []
  else if cr.isHostStatic then
    case cr.staticHostLower of
      Just sh | sh == hostLower -> Just []
      _ -> Nothing
  else
    let
      input = if cr.route.utf8 then stringToCodePoints hostLower else stringToUtf8Bytes hostLower
    in
      matchTokenSequence cr.hostForwardTokens 2147483647 false cr.route.utf8 true input

matchesPathTokens :: CompiledRoute -> String -> Boolean
matchesPathTokens cr pathStr =
  case matchPathCaptures cr pathStr true of
    Just _ -> true
    Nothing -> false

matchPathCaptures :: CompiledRoute -> String -> Boolean -> Maybe (Array (Tuple String String))
matchPathCaptures cr pathStr allowOptTrailingSlash =
  let
    utf8 = cr.route.utf8
    input = if utf8 then stringToCodePoints pathStr else stringToUtf8Bytes pathStr
    tokens =
      if allowOptTrailingSlash && cr.hasTrailingSlash then
        stripFinalSlashFromTokens cr.forwardTokens
      else
        cr.forwardTokens
  in
    matchTokenSequence tokens cr.firstOptional allowOptTrailingSlash utf8 false input

stripFinalSlashFromTokens :: Array CompiledToken -> Array CompiledToken
stripFinalSlashFromTokens tokens =
  let n = Array.length tokens
  in
    if n == 0 then tokens
    else case Array.index tokens (n - 1) of
      Just (TextToken tt) ->
        let
          uLen = Array.length tt.units
          tLen = CU.length tt.text
        in
          if uLen > 0 && Array.index tt.units (uLen - 1) == Just 47 then
            if uLen == 1 then
              Array.slice 0 (n - 1) tokens
            else
              let
                trimmedTok = TextToken
                  { text: CU.slice 0 (tLen - 1) tt.text
                  , units: Array.slice 0 (uLen - 1) tt.units
                  }
              in
                case Array.updateAt (n - 1) trimmedTok tokens of
                  Just arr -> arr
                  Nothing -> tokens
          else tokens
      _ -> tokens

-- | Core token-sequence matcher with zero-backtracking possessive fast-path and
-- | exact PCRE-ordered backtracking for greedy/lazy/adjacent variables.
matchTokenSequence
  :: Array CompiledToken
  -> Int
  -> Boolean
  -> Boolean
  -> Boolean
  -> Array Int
  -> Maybe (Array (Tuple String String))
matchTokenSequence tokens firstOptional allowOptSlash utf8 caseInsensitive input =
  go 0 0 []
  where
  nTok = Array.length tokens
  inLen = Array.length input

  isAtEnd pos =
    pos == inLen || (allowOptSlash && pos == inLen - 1 && Array.index input pos == Just 47)

  sliceToString start end =
    let seg = Array.slice start end input
    in if utf8 then codePointsToString seg else utf8BytesToString seg

  matchUnitsAt pos units =
    let uLen = Array.length units
    in
      if pos + uLen > inLen then false
      else check 0 uLen
    where
    check j uLen
      | j >= uLen = true
      | otherwise = case Array.index units j, Array.index input (pos + j) of
          Just eu, Just iu ->
            if unitEq caseInsensitive eu iu then check (j + 1) uLen else false
          _, _ -> false

  go idx pos caps
    | idx >= nTok =
        if isAtEnd pos then Just caps else Nothing
    | otherwise = case Array.index tokens idx of
        Nothing ->
          if isAtEnd pos then Just caps else Nothing
        Just (TextToken tt) ->
          if matchUnitsAt pos tt.units then
            go (idx + 1) (pos + Array.length tt.units) caps
          else Nothing
        Just (VarToken vt) ->
          if idx == 0 && firstOptional == 0 then
            -- Separator is required even when variable 0 (and all following) are omitted.
            case matchSep vt.sepUnit pos of
              Nothing -> Nothing
              Just afterSep ->
                case tryVarToken vt idx afterSep caps of
                  Just res -> Just res
                  Nothing ->
                    if isAtEnd afterSep then Just caps else Nothing
          else if idx >= firstOptional then
            -- Optional variable: greedy preference to match (sep + var + rest); else omit rest.
            case matchSep vt.sepUnit pos of
              Just afterSep ->
                case tryVarToken vt idx afterSep caps of
                  Just res -> Just res
                  Nothing -> if isAtEnd pos then Just caps else Nothing
              Nothing ->
                if isAtEnd pos then Just caps else Nothing
          else
            -- Mandatory variable
            case matchSep vt.sepUnit pos of
              Nothing -> Nothing
              Just afterSep -> tryVarToken vt idx afterSep caps

  matchSep mSep pos = case mSep of
    Nothing -> Just pos
    Just sep ->
      case Array.index input pos of
        Just ch | unitEq caseInsensitive sep ch -> Just (pos + 1)
        _ -> Nothing

  tryVarToken vt idx varStart caps =
    case matchPossessiveSingle vt.matcher input varStart of
      Just endPos ->
        let val = sliceToString varStart endPos
        in go (idx + 1) endPos (Array.snoc caps (Tuple vt.name val))
      Nothing ->
        let ends = matchAt vt.matcher input varStart
        in tryEnds vt.name idx varStart caps ends 0 (Array.length ends)

  tryEnds varName idx varStart caps ends eIdx eLen
    | eIdx >= eLen = Nothing
    | otherwise = case Array.index ends eIdx of
        Nothing -> Nothing
        Just endPos ->
          let val = sliceToString varStart endPos
          in
            case go (idx + 1) endPos (Array.snoc caps (Tuple varName val)) of
              Just res -> Just res
              Nothing -> tryEnds varName idx varStart caps ends (eIdx + 1) eLen

unitEq :: Boolean -> Int -> Int -> Boolean
unitEq ci a b
  | a == b = true
  | not ci = false
  | otherwise = lowerUnit a == lowerUnit b
  where
  lowerUnit c
    | c >= 65 && c <= 90 = c + 32
    | c >= 0xC0 && c <= 0xD6 = c + 32
    | c >= 0xD8 && c <= 0xDE = c + 32
    | otherwise = c

endsWithStr :: String -> String -> Boolean
endsWithStr s suffix =
  let
    sLen = CU.length s
    sufLen = CU.length suffix
  in
    sLen >= sufLen && CU.slice (sLen - sufLen) sLen s == suffix

appendUnique :: Array String -> Array String -> Array String
appendUnique base added =
  foldl (\acc s -> if Array.elem s acc then acc else Array.snoc acc s) base added

-- | Computes router structural diagnostics (radix tree stats + fast-matcher coverage).
routerStats :: CompiledRouter -> RouterStats
routerStats router =
  let
    rStats = computeRadixStats router.radixTree
    counts = foldl
      (\acc (Tuple _ cr) ->
        let
          toks = cr.forwardTokens <> cr.hostForwardTokens
        in
          foldl
            (\a tok -> case tok of
              TextToken _ -> a
              VarToken vt ->
                if fastMatcherKindName vt.matcher == "FastGeneral" then
                  a { general = a.general + 1 }
                else
                  a { fast = a.fast + 1 }
            )
            acc
            toks
      )
      { fast: 0, general: 0 }
      router.compiledByName
  in
    { totalRoutes: router.totalRoutes
    , staticRouteCount: router.staticMap.routeCount
    , staticBucketCount: router.staticMap.entryCount
    , dynamicRouteCount: rStats.dynamicRouteCount
    , radixStats: rStats
    , fastMatcherCount: counts.fast
    , generalRegexCount: counts.general
    }
