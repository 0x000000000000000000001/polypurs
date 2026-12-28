module Symfony.Routing.Compiler
  ( CompiledToken(..)
  , CompiledRoute
  , route
  , withDefaults
  , withDefault
  , withNullDefault
  , withDefaultQuery
  , withRequirements
  , withRequirement
  , withHost
  , withMethods
  , withSchemes
  , withUtf8
  , withMapping
  , setRoutePath
  , addCollectionPrefix
  , addCollectionNamePrefix
  , setCollectionHost
  , addCollectionDefaults
  , addCollectionRequirements
  , setCollectionSchemes
  , setCollectionMethods
  , compileRoute
  , pregQuote
  , separators
  , isSeparatorChar
  ) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), isJust)
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Symfony.Routing.Encoding (isAsciiString, stringToCodePoints, stringToUtf8Bytes)
import Symfony.Routing.Regex (CompiledMatcher, compileMatcher, compileMatcherNoLookaround)
import Symfony.Routing.Types (CompileError(..), ParamMap, ParamMapping(..), ParamValue, QueryValue, Route, RouteCollection, asciiToLower, asciiToUpper, hasKeyAssoc, lookupAssoc, mergeAssoc, mergeQueryAssoc, removeAssoc, setAssoc, trimLeadingSlashes, trimPhp, trimTrailingSlashes)

separators :: String
separators = "/,;.:-_~+*=@|"

variableMaxLength :: Int
variableMaxLength = 32

reservedAttributes :: Array String
reservedAttributes = [ "_controller", "_firewall", "_firewall_context" ]

redirectTargetCandidates :: String -> Array String
redirectTargetCandidates ctrl = case ctrl of
  "Symfony\\Bundle\\FrameworkBundle\\Controller\\RedirectController" -> [ "route", "path" ]
  "Symfony\\Bundle\\FrameworkBundle\\Controller\\RedirectController::__invoke" -> [ "route", "path" ]
  "Symfony\\Bundle\\FrameworkBundle\\Controller\\RedirectController::urlRedirectAction" -> [ "path" ]
  "Symfony\\Bundle\\FrameworkBundle\\Controller\\RedirectController::redirectAction" -> [ "route" ]
  "Symfony\\Component\\Routing\\Controller\\RedirectController" -> [ "route", "path" ]
  "Symfony\\Component\\Routing\\Controller\\RedirectController::__invoke" -> [ "route", "path" ]
  "Symfony\\Component\\Routing\\Controller\\RedirectController::urlRedirectAction" -> [ "path" ]
  "Symfony\\Component\\Routing\\Controller\\RedirectController::redirectAction" -> [ "route" ]
  _ -> []

trimLeadingBackslashes :: String -> String
trimLeadingBackslashes s =
  let
    len = CU.length s
    start = scan 0 len
  in
    if start == 0 then s else CU.slice start len s
  where
  scan i n
    | i >= n = n
    | otherwise = case CU.charAt i s of
        Just c | toCharCode c == 92 -> scan (i + 1) n
        _ -> i

getRedirectTarget :: Route -> Maybe String
getRedirectTarget r =
  case lookupAssoc "_controller" r.defaults of
    Just (Just ctrl) ->
      let targets = redirectTargetCandidates (trimLeadingBackslashes ctrl)
      in findFirstNonNull targets 0 (Array.length targets)
    _ -> Nothing
  where
  findFirstNonNull targets i n
    | i >= n = Nothing
    | otherwise = case Array.index targets i of
        Nothing -> Nothing
        Just t -> case lookupAssoc t r.defaults of
          Just (Just _) -> Just t
          _ -> findFirstNonNull targets (i + 1) n

isSeparatorChar :: Int -> Boolean
isSeparatorChar c =
  c == 47 -- '/'
    || c == 44 -- ','
    || c == 59 -- ';'
    || c == 46 -- '.'
    || c == 58 -- ':'
    || c == 45 -- '-'
    || c == 95 -- '_'
    || c == 126 -- '~'
    || c == 43 -- '+'
    || c == 42 -- '*'
    || c == 61 -- '='
    || c == 64 -- '@'
    || c == 124 -- '|'

data CompiledToken
  = TextToken
      { text :: String
      , units :: Array Int
      }
  | VarToken
      { separator :: String
      , sepUnit :: Maybe Int
      , regex :: String
      , name :: String
      , utf8 :: Boolean
      , important :: Boolean
      , matcher :: CompiledMatcher
      , genMatcher :: CompiledMatcher
      }

type CompiledRoute =
  { route :: Route
  , staticPrefix :: String
  , trimmedStaticPrefix :: String
  , regex :: String
  , forwardTokens :: Array CompiledToken
  , tokens :: Array CompiledToken -- reversed order, matching Symfony CompiledRoute::getTokens()
  , pathVariables :: Array String
  , firstOptional :: Int
  , hasTrailingSlash :: Boolean
  , hasTrailingVar :: Boolean
  , hostRegex :: Maybe String
  , hostForwardTokens :: Array CompiledToken
  , hostTokens :: Array CompiledToken -- reversed order
  , hostVariables :: Array String
  , variables :: Array String -- unique union (host ++ path)
  , isStatic :: Boolean
  , isHostStatic :: Boolean
  , staticHostLower :: Maybe String
  }

-- | Route smart constructors and builders (exact Symfony Route semantics).

emptyRoute :: Route
emptyRoute =
  { path: "/"
  , host: ""
  , defaults: []
  , defaultQuery: []
  , requirements: []
  , methods: []
  , schemes: []
  , utf8: false
  , mapping: []
  , emptyRequirementError: Nothing
  }

route :: String -> Route
route pattern = setRoutePath pattern emptyRoute

setRoutePath :: String -> Route -> Route
setRoutePath rawPattern r =
  let
    res = extractInlineDefaultsAndRequirements rawPattern r
    normalized = "/" <> trimLeadingSlashes (trimPhp res.pattern)
  in
    res.route { path = normalized }

withHost :: String -> Route -> Route
withHost rawHost r =
  let
    res = extractInlineDefaultsAndRequirements rawHost r
  in
    res.route { host = res.pattern }

withDefaults :: ParamMap -> Route -> Route
withDefaults defs r =
  let
    filtered =
      if isLocalizedRoute r then removeAssoc "_locale" defs
      else defs
  in
    r { defaults = mergeAssoc r.defaults filtered }

withDefault :: String -> String -> Route -> Route
withDefault k v r
  | k == "_locale" && isLocalizedRoute r = r
  | otherwise = r { defaults = setAssoc k (Just v) r.defaults }

withNullDefault :: String -> Route -> Route
withNullDefault k r
  | k == "_locale" && isLocalizedRoute r = r
  | otherwise = r { defaults = setAssoc k Nothing r.defaults }

withDefaultQuery :: Array (Tuple String QueryValue) -> Route -> Route
withDefaultQuery q r = r { defaultQuery = mergeQueryAssoc r.defaultQuery q }

withRequirements :: Array (Tuple String String) -> Route -> Route
withRequirements reqs r =
  let
    filtered =
      if isLocalizedRoute r then removeAssoc "_locale" reqs
      else reqs
  in
    foldl (\acc (Tuple k v) -> withRequirement k v acc) r filtered

withRequirement :: String -> String -> Route -> Route
withRequirement k rawRegex r
  | k == "_locale" && isLocalizedRoute r = r
  | otherwise =
      case sanitizeRequirement rawRegex of
        Nothing -> r { emptyRequirementError = Just k }
        Just clean -> r { requirements = setAssoc k clean r.requirements }

withMethods :: Array String -> Route -> Route
withMethods ms r = r { methods = map asciiToUpper ms }

withSchemes :: Array String -> Route -> Route
withSchemes ss r = r { schemes = map asciiToLower ss }

withUtf8 :: Boolean -> Route -> Route
withUtf8 flag r = r { utf8 = flag }

withMapping :: Array (Tuple String ParamMapping) -> Route -> Route
withMapping ms r = r { mapping = mergeAssoc r.mapping ms }

-- | RouteCollection bulk mutations (exact Symfony RouteCollection semantics).

addCollectionPrefix :: String -> ParamMap -> Array (Tuple String String) -> RouteCollection -> RouteCollection
addCollectionPrefix rawPrefix defs reqs col =
  let
    prefix = trimTrailingSlashes (trimLeadingSlashes (trimPhp rawPrefix))
  in
    if prefix == "" then col
    else
      col
        { entries = map
            (\e ->
              let
                r1 = setRoutePath ("/" <> prefix <> e.route.path) e.route
                r2 = withDefaults defs r1
                r3 = withRequirements reqs r2
              in
                e { route = r3 }
            )
            col.entries
        }

addCollectionNamePrefix :: String -> RouteCollection -> RouteCollection
addCollectionNamePrefix prefix col =
  let
    hasName n = Array.any (\e -> e.name == n) col.entries || hasKeyAssoc n col.aliases
    entries' = map
      (\e ->
        let
          r' = case lookupAssoc "_canonical_route" e.route.defaults of
            Just (Just canon) -> e.route { defaults = setAssoc "_canonical_route" (Just (prefix <> canon)) e.route.defaults }
            _ -> e.route
        in
          e { name = prefix <> e.name, route = r' }
      )
      col.entries
    aliases' = map
      (\(Tuple k target) ->
        let target' = if hasName target then prefix <> target else target
        in Tuple (prefix <> k) target'
      )
      col.aliases
  in
    { entries: entries', aliases: aliases' }

setCollectionHost :: String -> ParamMap -> Array (Tuple String String) -> RouteCollection -> RouteCollection
setCollectionHost host defs reqs col =
  col
    { entries = map
        (\e -> e { route = withRequirements reqs (withDefaults defs (withHost host e.route)) })
        col.entries
    }

addCollectionDefaults :: ParamMap -> RouteCollection -> RouteCollection
addCollectionDefaults defs col =
  if Array.null defs then col
  else col { entries = map (\e -> e { route = withDefaults defs e.route }) col.entries }

addCollectionRequirements :: Array (Tuple String String) -> RouteCollection -> RouteCollection
addCollectionRequirements reqs col =
  if Array.null reqs then col
  else col { entries = map (\e -> e { route = withRequirements reqs e.route }) col.entries }

setCollectionSchemes :: Array String -> RouteCollection -> RouteCollection
setCollectionSchemes ss col =
  col { entries = map (\e -> e { route = withSchemes ss e.route }) col.entries }

setCollectionMethods :: Array String -> RouteCollection -> RouteCollection
setCollectionMethods ms col =
  col { entries = map (\e -> e { route = withMethods ms e.route }) col.entries }

-- | Helpers matching Symfony Route internals.

isLocalizedRoute :: Route -> Boolean
isLocalizedRoute r =
  case lookupAssoc "_locale" r.defaults, lookupAssoc "_canonical_route" r.defaults, lookupAssoc "_locale" r.requirements of
    Just (Just loc), Just (Just _), Just req -> req == pregQuote loc
    _, _, _ -> false

sanitizeRequirement :: String -> Maybe String
sanitizeRequirement raw =
  let
    s1 =
      if CU.take 1 raw == "^" then CU.drop 1 raw
      else if CU.take 2 raw == "\\A" then CU.drop 2 raw
      else raw
    len1 = CU.length s1
    s2 =
      if len1 >= 1 && CU.slice (len1 - 1) len1 s1 == "$" then
        CU.slice 0 (len1 - 1) s1
      else if len1 >= 2 && CU.indexOf (Pattern "\\z") s1 == Just (len1 - 2) then
        CU.slice 0 (len1 - 2) s1
      else s1
  in
    if s2 == "" then Nothing else Just s2

-- | Extracts inline {!var:target.prop<regex>?default} from path or host.
extractInlineDefaultsAndRequirements :: String -> Route -> { pattern :: String, route :: Route }
extractInlineDefaultsAndRequirements pat r0 =
  if not (containsAnyInlineMarker pat) then
    { pattern: pat, route: r0 }
  else
    let
      len = CU.length pat
      loop i acc routeAcc =
        if i >= len then { pattern: acc, route: routeAcc }
        else case CU.charAt i pat of
          Just c | toCharCode c == 123 -> -- '{'
            case parseInlinePlaceholder pat len i of
              Nothing -> loop (i + 1) (acc <> "{") routeAcc
              Just ph ->
                let
                  r1 = case ph.defaultVal of
                    Nothing -> routeAcc
                    Just mv -> case mv of
                      Nothing -> withNullDefault ph.varName routeAcc
                      Just dv -> withDefault ph.varName dv routeAcc
                  r2 = case ph.reqVal of
                    Nothing -> r1
                    Just rv -> withRequirement ph.varName rv r1
                  r3 = case ph.mappingVal of
                    Nothing -> r2
                    Just mv -> r2 { mapping = setAssoc ph.varName mv r2.mapping }
                  replacement = "{" <> (if ph.important then "!" else "") <> ph.varName <> "}"
                in
                  loop ph.next (acc <> replacement) r3
          Just c -> loop (i + 1) (acc <> CU.singleton c) routeAcc
          Nothing -> { pattern: acc, route: routeAcc }
    in
      loop 0 "" r0

containsAnyInlineMarker :: String -> Boolean
containsAnyInlineMarker s =
  isJust (CU.indexOf (Pattern "?") s)
    || isJust (CU.indexOf (Pattern "<") s)
    || isJust (CU.indexOf (Pattern ":") s)

type InlinePlaceholder =
  { important :: Boolean
  , varName :: String
  , mappingVal :: Maybe ParamMapping
  , reqVal :: Maybe String
  , defaultVal :: Maybe ParamValue
  , next :: Int
  }

isVarNameUnit :: Int -> Boolean
isVarNameUnit c =
  (c >= 48 && c <= 57)
    || (c >= 65 && c <= 90)
    || (c >= 97 && c <= 122)
    || c == 95
    || c >= 128

scanVarName :: String -> Int -> Int -> Int
scanVarName s len start = go start
  where
  go i
    | i >= len = i
    | otherwise = case CU.charAt i s of
        Just c | isVarNameUnit (toCharCode c) -> go (i + 1)
        _ -> i

parseInlinePlaceholder :: String -> Int -> Int -> Maybe InlinePlaceholder
parseInlinePlaceholder pat len openPos =
  let
    p0 = openPos + 1
    imp = p0 < len && CU.charAt p0 pat == Just '!'
    p1 = if imp then p0 + 1 else p0
    nameEnd = scanVarName pat len p1
  in
    if nameEnd == p1 then Nothing
    else
      let
        varName = CU.slice p1 nameEnd pat
        -- Optional :target or :target.prop
        mapRes =
          if nameEnd < len && CU.charAt nameEnd pat == Just ':' then
            let
              tStart = nameEnd + 1
              tEnd = scanVarName pat len tStart
            in
              if tEnd == tStart then Nothing
              else
                let target = CU.slice tStart tEnd pat
                in
                  if tEnd < len && CU.charAt tEnd pat == Just '.' then
                    let
                      prStart = tEnd + 1
                      prEnd = scanVarName pat len prStart
                    in
                      if prEnd == prStart then Just { val: Just (MapTarget target), pos: tEnd }
                      else Just { val: Just (MapProperty target (CU.slice prStart prEnd pat)), pos: prEnd }
                  else Just { val: Just (MapTarget target), pos: tEnd }
          else Just { val: Nothing, pos: nameEnd }
      in
        case mapRes of
          Nothing -> Nothing
          Just mr ->
            -- Optional <requirement> (non-greedy up to first '>')
            let
              reqRes =
                if mr.pos < len && CU.charAt mr.pos pat == Just '<' then
                  case findCharFrom pat len (mr.pos + 1) 62 of -- '>'
                    Nothing -> Nothing
                    Just closeAngle ->
                      Just { val: Just (CU.slice (mr.pos + 1) closeAngle pat), pos: closeAngle + 1 }
                else Just { val: Nothing, pos: mr.pos }
            in
              case reqRes of
                Nothing -> Nothing
                Just rr ->
                  -- Optional ?default (up to '}')
                  let
                    defRes =
                      if rr.pos < len && CU.charAt rr.pos pat == Just '?' then
                        case findCharFrom pat len (rr.pos + 1) 125 of -- '}'
                          Nothing -> Nothing
                          Just closeBrace ->
                            let
                              rawDef = CU.slice (rr.pos + 1) closeBrace pat
                              defVal = if rawDef == "" then Nothing else Just rawDef
                            in
                              Just { val: Just defVal, pos: closeBrace }
                      else Just { val: Nothing, pos: rr.pos }
                  in
                    case defRes of
                      Nothing -> Nothing
                      Just dr ->
                        if dr.pos < len && CU.charAt dr.pos pat == Just '}' then
                          Just
                            { important: imp
                            , varName
                            , mappingVal: mr.val
                            , reqVal: rr.val
                            , defaultVal: dr.val
                            , next: dr.pos + 1
                            }
                        else Nothing

findCharFrom :: String -> Int -> Int -> Int -> Maybe Int
findCharFrom s len start target = go start
  where
  go i
    | i >= len = Nothing
    | otherwise = case CU.charAt i s of
        Just c | toCharCode c == target -> Just i
        _ -> go (i + 1)

-- | RouteCompiler::compile implementation.

compileRoute :: Route -> Either CompileError CompiledRoute
compileRoute r0 = do
  case r0.emptyRequirementError of
    Just k -> Left (EmptyRequirement k)
    Nothing -> pure unit
  let redirectTarget = getRedirectTarget r0
  -- Compile host BEFORE localized _locale inlining (matching Symfony RouteCompiler::compile)
  hostRes <-
    if r0.host == "" then
      Right { regex: Nothing, forwardTokens: [], tokens: [], variables: [] }
    else do
      hr <- compilePattern r0 r0.host true
      validateHostVariables r0 redirectTarget hr.variables
      Right
        { regex: Just hr.regex
        , forwardTokens: hr.forwardTokens
        , tokens: hr.tokens
        , variables: hr.variables
        }
  let r = inlineLocalizedRoute r0
  -- Compile path
  pathRes <- compilePattern r r.path false
  validatePathVariables r redirectTarget pathRes.variables
  let allVars = dedupStrings (hostRes.variables <> pathRes.variables)
  let isStatic = Array.null pathRes.variables
  let isHostStatic = r.host == "" || Array.null hostRes.variables
  let staticHostLower = if r.host /= "" && isHostStatic then Just (asciiToLower r.host) else Nothing
  let hasTrailingSlash = r.path /= "/" && endsWithLiteralSlash pathRes.forwardTokens
  let hasTrailingVar = patternEndsWithVar r.path
  let trimmedStaticPrefix = trimTrailingSlashes pathRes.staticPrefix
  Right
    { route: r
    , staticPrefix: pathRes.staticPrefix
    , trimmedStaticPrefix
    , regex: pathRes.regex
    , forwardTokens: pathRes.forwardTokens
    , tokens: pathRes.tokens
    , pathVariables: pathRes.variables
    , firstOptional: pathRes.firstOptional
    , hasTrailingSlash
    , hasTrailingVar
    , hostRegex: hostRes.regex
    , hostForwardTokens: hostRes.forwardTokens
    , hostTokens: hostRes.tokens
    , hostVariables: hostRes.variables
    , variables: allVars
    , isStatic
    , isHostStatic
    , staticHostLower
    }

inlineLocalizedRoute :: Route -> Route
inlineLocalizedRoute r =
  case lookupAssoc "_locale" r.defaults, lookupAssoc "_canonical_route" r.defaults, lookupAssoc "_locale" r.requirements of
    Just (Just locale), Just (Just _), Just req | req == pregQuote locale ->
      let
        reqs' = removeAssoc "_locale" r.requirements
        path1 = replaceAll "{_locale}" locale r.path
        path2 = replaceAll "{!_locale}" locale path1
      in
        r { requirements = reqs', path = path2 }
    _, _, _ -> r

replaceAll :: String -> String -> String -> String
replaceAll needle repl haystack =
  if nLen == 0 then haystack
  else go 0 ""
  where
  nLen = CU.length needle
  hLen = CU.length haystack
  go i acc =
    let rem = CU.slice i hLen haystack
    in
      case CU.indexOf (Pattern needle) rem of
        Nothing -> acc <> rem
        Just idx ->
          go (i + idx + nLen) (acc <> CU.slice 0 idx rem <> repl)

validateHostVariables :: Route -> Maybe String -> Array String -> Either CompileError Unit
validateHostVariables r redirectTarget vars = go 0
  where
  n = Array.length vars
  go i
    | i >= n = Right unit
    | otherwise = case Array.index vars i of
        Nothing -> Right unit
        Just v ->
          if Array.elem v reservedAttributes then Left (ReservedParameter r.host v)
          else case getMappedReserved r v of
            Just attr -> Left (ReservedMappedParameter r.host v attr)
            Nothing ->
              if redirectTarget == Just v then Left (RedirectTargetOverride r.host v)
              else go (i + 1)

validatePathVariables :: Route -> Maybe String -> Array String -> Either CompileError Unit
validatePathVariables r redirectTarget vars = go 0
  where
  n = Array.length vars
  go i
    | i >= n = Right unit
    | otherwise = case Array.index vars i of
        Nothing -> Right unit
        Just v ->
          if v == "_fragment" || Array.elem v reservedAttributes then Left (ReservedParameter r.path v)
          else case getMappedReserved r v of
            Just attr -> Left (ReservedMappedParameter r.path v attr)
            Nothing ->
              if redirectTarget == Just v then Left (RedirectTargetOverride r.path v)
              else go (i + 1)

getMappedReserved :: Route -> String -> Maybe String
getMappedReserved r param =
  case lookupAssoc param r.mapping of
    Just (MapTarget t) -> if Array.elem t reservedAttributes then Just t else Nothing
    Just (MapProperty t _) -> if Array.elem t reservedAttributes then Just t else Nothing
    Nothing -> Nothing

type PatternCompileOut =
  { staticPrefix :: String
  , regex :: String
  , forwardTokens :: Array CompiledToken
  , tokens :: Array CompiledToken
  , variables :: Array String
  , firstOptional :: Int
  }

type RawPlaceholder =
  { start :: Int
  , end :: Int
  , important :: Boolean
  , name :: String
  }

findPlaceholders :: String -> Array RawPlaceholder
findPlaceholders pat = go 0 []
  where
  len = CU.length pat
  go i acc
    | i >= len = acc
    | otherwise = case CU.charAt i pat of
        Just c | toCharCode c == 123 -> -- '{'
          let
            p0 = i + 1
            imp = p0 < len && CU.charAt p0 pat == Just '!'
            p1 = if imp then p0 + 1 else p0
            nameEnd = scanVarName pat len p1
          in
            if nameEnd > p1 && nameEnd < len && CU.charAt nameEnd pat == Just '}' then
              let
                ph =
                  { start: i
                  , end: nameEnd + 1
                  , important: imp
                  , name: CU.slice p1 nameEnd pat
                  }
              in
                go (nameEnd + 1) (Array.snoc acc ph)
            else
              go (i + 1) acc
        _ -> go (i + 1) acc

compilePattern :: Route -> String -> Boolean -> Either CompileError PatternCompileOut
compilePattern r pattern isHost = do
  let needsUtf8 = r.utf8
  when (not needsUtf8 && not (isAsciiString pattern)) do
    Left (Utf8Required ("UTF-8 pattern without utf8 option: " <> pattern))
  let defaultSep = if isHost then "." else "/"
  let placeholders = findPlaceholders pattern
  let phCount = Array.length placeholders
  let patLen = CU.length pattern
  let toUnits str = if needsUtf8 then stringToCodePoints str else stringToUtf8Bytes str
  let
    step i pos tokensAcc varsAcc =
      if i >= phCount then
        let
          finalTokens =
            if pos < patLen then
              let tailTxt = CU.slice pos patLen pattern
              in Array.snoc tokensAcc (TextToken { text: tailTxt, units: toUnits tailTxt })
            else tokensAcc
        in
          Right { tokens: finalTokens, vars: varsAcc }
      else case Array.index placeholders i of
        Nothing -> Right { tokens: tokensAcc, vars: varsAcc }
        Just ph -> do
          let varName = ph.name
          when (startsWithDigit varName) do
            Left (DigitVariableName pattern varName)
          when (Array.elem varName varsAcc) do
            Left (DuplicateVariable pattern varName)
          when (Array.length (stringToUtf8Bytes varName) > variableMaxLength) do
            Left (VariableTooLong pattern varName)
          let precedingText = CU.slice pos ph.start pattern
          let precLen = CU.length precedingText
          let
            precCharInfo =
              if precLen == 0 then { ch: "", isSep: false, sepUnit: Nothing }
              else
                let
                  lastStr = CU.slice (precLen - 1) precLen precedingText
                  lastCode = case CU.charAt (precLen - 1) precedingText of
                    Just c -> toCharCode c
                    Nothing -> 0
                  isSep = isSeparatorChar lastCode
                in
                  { ch: lastStr, isSep, sepUnit: if isSep then Just lastCode else Nothing }
          let
            tokens1 =
              if precCharInfo.isSep && precLen > 1 then
                let txt = CU.slice 0 (precLen - 1) precedingText
                in Array.snoc tokensAcc (TextToken { text: txt, units: toUnits txt })
              else if not precCharInfo.isSep && precLen > 0 then
                Array.snoc tokensAcc (TextToken { text: precedingText, units: toUnits precedingText })
              else tokensAcc
          let followingPattern = CU.slice ph.end patLen pattern
          regexp <- case lookupAssoc varName r.requirements of
            Nothing ->
              let
                nextSep = findNextSeparator followingPattern
                extraSep = if nextSep /= "" && nextSep /= defaultSep then pregQuote nextSep else ""
                base = "[^" <> pregQuote defaultSep <> extraSep <> "]+"
                possessive = (nextSep /= "" && not (startsWithPlainPlaceholder followingPattern)) || followingPattern == ""
              in
                Right (if possessive then base <> "+" else base)
            Just rawReq -> do
              when (not needsUtf8 && (not (isAsciiString rawReq) || hasUtf8RegexEscape rawReq)) do
                Left (Utf8Required ("UTF-8 requirement without utf8 option for " <> varName))
              Right (transformCapturingGroupsToNonCapturings rawReq)
          compiledMatcher <- case compileMatcher regexp needsUtf8 isHost of
            Left err -> Left (InvalidRegex regexp err)
            Right m -> Right m
          compiledGenMatcher <- case compileMatcherNoLookaround regexp needsUtf8 isHost of
            Left err -> Left (InvalidRegex regexp err)
            Right m -> Right m
          let
            varTok = VarToken
              { separator: if precCharInfo.isSep then precCharInfo.ch else ""
              , sepUnit: precCharInfo.sepUnit
              , regex: regexp
              , name: varName
              , utf8: needsUtf8
              , important: ph.important
              , matcher: compiledMatcher
              , genMatcher: compiledGenMatcher
              }
          step (i + 1) ph.end (Array.snoc tokens1 varTok) (Array.snoc varsAcc varName)
  built <- step 0 0 [] []
  let forwardTokens = built.tokens
  let nTok = Array.length forwardTokens
  let
    firstOptional =
      if isHost then 2147483647
      else computeFirstOptional r forwardTokens (nTok - 1) 2147483647
  let staticPrefix = determineStaticPrefix r forwardTokens
  let regexBody = buildFullRegex forwardTokens firstOptional
  let flags = "sD" <> (if isHost then "i" else "") <> (if needsUtf8 then "u" else "")
  let fullRegex = "{^" <> regexBody <> "$}" <> flags
  Right
    { staticPrefix
    , regex: fullRegex
    , forwardTokens
    , tokens: Array.reverse forwardTokens
    , variables: built.vars
    , firstOptional
    }

computeFirstOptional :: Route -> Array CompiledToken -> Int -> Int -> Int
computeFirstOptional r tokens idx acc
  | idx < 0 = acc
  | otherwise = case Array.index tokens idx of
      Just (VarToken vt) | not vt.important && hasKeyAssoc vt.name r.defaults ->
        computeFirstOptional r tokens (idx - 1) idx
      _ -> acc

determineStaticPrefix :: Route -> Array CompiledToken -> String
determineStaticPrefix r tokens = case Array.index tokens 0 of
  Nothing -> ""
  Just (VarToken vt) ->
    if hasKeyAssoc vt.name r.defaults || vt.separator == "/" then ""
    else vt.separator
  Just (TextToken tt) ->
    case Array.index tokens 1 of
      Just (VarToken vt1) | vt1.separator /= "/" && not (hasKeyAssoc vt1.name r.defaults) ->
        tt.text <> vt1.separator
      _ -> tt.text

buildFullRegex :: Array CompiledToken -> Int -> String
buildFullRegex tokens firstOptional = go 0 ""
  where
  nbTokens = Array.length tokens
  go i acc
    | i >= nbTokens = acc
    | otherwise = go (i + 1) (acc <> computeTokenRegex tokens nbTokens i firstOptional)

computeTokenRegex :: Array CompiledToken -> Int -> Int -> Int -> String
computeTokenRegex tokens nbTokens idx firstOptional =
  case Array.index tokens idx of
    Nothing -> ""
    Just (TextToken tt) -> pregQuote tt.text
    Just (VarToken vt) ->
      if idx == 0 && firstOptional == 0 then
        if nbTokens == 1 then
          pregQuote vt.separator <> "(?P<" <> vt.name <> ">" <> vt.regex <> ")?"
        else
          pregQuote vt.separator <> "(?:(?P<" <> vt.name <> ">" <> vt.regex <> ")"
      else
        let
          base = pregQuote vt.separator <> "(?P<" <> vt.name <> ">" <> vt.regex <> ")"
        in
          if idx >= firstOptional then
            let
              opened = "(?:" <> base
              closing = if nbTokens - 1 == idx then repeatStr ")?" (nbTokens - firstOptional) else ""
            in
              opened <> closing
          else base

repeatStr :: String -> Int -> String
repeatStr s n = go n ""
  where
  go k acc
    | k <= 0 = acc
    | otherwise = go (k - 1) (acc <> s)

findNextSeparator :: String -> String
findNextSeparator pattern =
  if pattern == "" then ""
  else
    let stripped = stripPlainPlaceholders pattern
    in
      if stripped == "" then ""
      else case CU.charAt 0 stripped of
        Just c -> if isSeparatorChar (toCharCode c) then CU.singleton c else ""
        Nothing -> ""

stripPlainPlaceholders :: String -> String
stripPlainPlaceholders pat = go 0 ""
  where
  len = CU.length pat
  go i acc
    | i >= len = acc
    | otherwise = case CU.charAt i pat of
        Just c | toCharCode c == 123 -> -- '{'
          let
            p1 = i + 1
            nameEnd = scanVarName pat len p1
          in
            if nameEnd > p1 && nameEnd < len && CU.charAt nameEnd pat == Just '}' then
              go (nameEnd + 1) acc
            else
              go (i + 1) (acc <> "{")
        Just c -> go (i + 1) (acc <> CU.singleton c)
        Nothing -> acc

startsWithPlainPlaceholder :: String -> Boolean
startsWithPlainPlaceholder s =
  let len = CU.length s
  in
    if len < 3 then false
    else case CU.charAt 0 s of
      Just c | toCharCode c == 123 ->
        let nameEnd = scanVarName s len 1
        in nameEnd > 1 && nameEnd < len && CU.charAt nameEnd s == Just '}'
      _ -> false

startsWithDigit :: String -> Boolean
startsWithDigit s = case CU.charAt 0 s of
  Just c ->
    let code = toCharCode c
    in code >= 48 && code <= 57
  Nothing -> false

hasUtf8RegexEscape :: String -> Boolean
hasUtf8RegexEscape s =
  let len = CU.length s
  in go 0 len
  where
  go i len
    | i >= len = false
    | otherwise = case CU.charAt i s of
        Just c | toCharCode c == 92 -> -- '\'
          case CU.charAt (i + 1) s of
            Nothing -> false
            Just nxt ->
              let code = toCharCode nxt
              in
                if code == 88 then true -- \X
                else if code == 112 || code == 80 then -- \p or \P
                  case CU.charAt (i + 2) s of
                    Just c2 ->
                      let cc = toCharCode c2
                      in if cc == 123 || cc == 67 || cc == 76 || cc == 77 || cc == 78 || cc == 80 || cc == 83 || cc == 90 then true
                         else go (i + 2) len
                    Nothing -> false
                else if code == 120 && CU.charAt (i + 2) s == Just '{' then -- \x{...} with 3+ hex digits
                  let hexCount = countHexFrom s len (i + 3)
                  in if hexCount >= 3 then true else go (i + 2) len
                else go (i + 2) len
        _ -> go (i + 1) len

countHexFrom :: String -> Int -> Int -> Int
countHexFrom s len start = go start 0
  where
  go i cnt
    | i >= len = cnt
    | otherwise = case CU.charAt i s of
        Just c ->
          let code = toCharCode c
          in if (code >= 48 && code <= 57) || (code >= 65 && code <= 70) || (code >= 97 && code <= 102)
             then go (i + 1) (cnt + 1)
             else cnt
        Nothing -> cnt

-- | Exact PHP preg_quote($str) without delimiter.
pregQuote :: String -> String
pregQuote s = go 0 ""
  where
  len = CU.length s
  go i acc
    | i >= len = acc
    | otherwise = case CU.charAt i s of
        Nothing -> acc
        Just c ->
          let code = toCharCode c
          in
            if isPregSpecial code then go (i + 1) (acc <> "\\" <> CU.singleton c)
            else go (i + 1) (acc <> CU.singleton c)
  isPregSpecial c =
    c == 46 || c == 92 || c == 43 || c == 42 || c == 63 || c == 91 || c == 94 || c == 93
      || c == 36 || c == 40 || c == 41 || c == 123 || c == 125 || c == 61 || c == 33
      || c == 60 || c == 62 || c == 124 || c == 58 || c == 45 || c == 35

-- | Exact Symfony RouteCompiler::transformCapturingGroupsToNonCapturings.
transformCapturingGroupsToNonCapturings :: String -> String
transformCapturingGroupsToNonCapturings regexp = go 0 ""
  where
  len = CU.length regexp
  go i acc
    | i >= len = acc
    | otherwise = case CU.charAt i regexp of
        Nothing -> acc
        Just c ->
          let code = toCharCode c
          in
            if code == 92 then -- '\'
              let chunk = CU.slice i (min len (i + 2)) regexp
              in go (i + 2) (acc <> chunk)
            else if code == 40 && i + 2 < len then -- '('
              case CU.charAt (i + 1) regexp of
                Just nxt ->
                  let ncode = toCharCode nxt
                  in
                    if ncode == 42 then -- '(*...'
                      go (i + 2) (acc <> "(*")
                    else if ncode == 63 then -- '(?...'
                      case matchNamedGroupPrefix regexp len (i + 1) of
                        Just endIdx -> go endIdx (acc <> "(?:")
                        Nothing -> go (i + 2) (acc <> "(?")
                    else
                      go (i + 1) (acc <> "(?:")
                Nothing -> go (i + 1) (acc <> "(")
            else
              go (i + 1) (acc <> CU.singleton c)

-- | Matches \?(?:P?<(?![=!])[^>]+>|'[^']+') starting at the '?'.
matchNamedGroupPrefix :: String -> Int -> Int -> Maybe Int
matchNamedGroupPrefix s len qPos =
  let p1 = qPos + 1
  in
    case CU.charAt p1 s of
      Just 'P' ->
        if CU.charAt (p1 + 1) s == Just '<' then
          matchAngleName s len (p1 + 2)
        else Nothing
      Just '<' -> matchAngleName s len (p1 + 1)
      Just '\'' ->
        case findCharFrom s len (p1 + 1) 39 of
          Just closeTick | closeTick > p1 + 1 -> Just (closeTick + 1)
          _ -> Nothing
      _ -> Nothing
  where
  matchAngleName str n start =
    case CU.charAt start str of
      Just '=' -> Nothing
      Just '!' -> Nothing
      Just '>' -> Nothing
      Nothing -> Nothing
      _ -> case findCharFrom str n start 62 of
        Just closeAngle -> Just (closeAngle + 1)
        Nothing -> Nothing

endsWithLiteralSlash :: Array CompiledToken -> Boolean
endsWithLiteralSlash tokens = case Array.last tokens of
  Just (TextToken tt) ->
    let len = CU.length tt.text
    in len > 0 && CU.slice (len - 1) len tt.text == "/"
  _ -> false

patternEndsWithVar :: String -> Boolean
patternEndsWithVar pat =
  let
    len = CU.length pat
    endPos = if len > 0 && CU.charAt (len - 1) pat == Just '/' then len - 1 else len
  in
    if endPos < 3 || CU.charAt (endPos - 1) pat /= Just '}' then false
    else
      let openPos = scanBackToOpen pat (endPos - 2)
      in openPos >= 0 && openPos < endPos - 2
  where
  scanBackToOpen s i
    | i < 0 = -1
    | otherwise = case CU.charAt i s of
        Just '{' -> i
        Just c | isVarNameUnit (toCharCode c) -> scanBackToOpen s (i - 1)
        _ -> -1

dedupStrings :: Array String -> Array String
dedupStrings arr = foldl (\acc s -> if Array.elem s acc then acc else Array.snoc acc s) [] arr
