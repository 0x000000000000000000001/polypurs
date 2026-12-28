module Symfony.Routing.Types
  ( ParamValue
  , ParamMap
  , QueryValue(..)
  , ParamMapping(..)
  , Route
  , RouteEntry
  , RouteCollection
  , RequestContext
  , ReferenceType(..)
  , StrictMode(..)
  , RouteMatch
  , RedirectMatch
  , MatchResult(..)
  , CompileError(..)
  , GenerateError(..)
  , defaultContext
  , makeContext
  , emptyCollection
  , addRoute
  , addRouteWithPriority
  , removeRoute
  , addAlias
  , addCollection
  , allRoutes
  , lookupRouteEntry
  , resolveRoute
  , lookupAssoc
  , hasKeyAssoc
  , setAssoc
  , removeAssoc
  , mergeAssoc
  , diffKeysAssoc
  , lookupQueryAssoc
  , setQueryAssoc
  , mergeQueryAssoc
  , asciiToLower
  , asciiToUpper
  , trimPhp
  , trimLeadingSlashes
  , trimTrailingSlashes
  , showCompileError
  , showGenerateError
  , showMatchResult
  ) where

import Prelude

import Data.Array as Array
import Data.Char (fromCharCode, toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..), snd)

type ParamValue = Maybe String

type ParamMap = Array (Tuple String ParamValue)

data QueryValue
  = QScalar String
  | QNull
  | QList (Array QueryValue)
  | QMap (Array (Tuple String QueryValue))

derive instance eqQueryValue :: Eq QueryValue

data ParamMapping
  = MapTarget String
  | MapProperty String String

derive instance eqParamMapping :: Eq ParamMapping

type Route =
  { path :: String
  , host :: String
  , defaults :: ParamMap
  , defaultQuery :: Array (Tuple String QueryValue)
  , requirements :: Array (Tuple String String)
  , methods :: Array String
  , schemes :: Array String
  , utf8 :: Boolean
  , mapping :: Array (Tuple String ParamMapping)
  , emptyRequirementError :: Maybe String
  }

type RouteEntry =
  { name :: String
  , route :: Route
  , priority :: Int
  }

type RouteCollection =
  { entries :: Array RouteEntry
  , aliases :: Array (Tuple String String)
  }

type RequestContext =
  { baseUrl :: String
  , method :: String
  , host :: String
  , scheme :: String
  , httpPort :: Int
  , httpsPort :: Int
  , pathInfo :: String
  , parameters :: ParamMap
  }

data ReferenceType
  = AbsoluteUrl
  | AbsolutePath
  | RelativePath
  | NetworkPath

derive instance eqReferenceType :: Eq ReferenceType

data StrictMode
  = Strict
  | NonStrict
  | Unchecked

derive instance eqStrictMode :: Eq StrictMode

type RouteMatch =
  { routeName :: String
  , params :: ParamMap
  , mapping :: Array (Tuple String ParamMapping)
  }

type RedirectMatch =
  { path :: String
  , routeName :: String
  , scheme :: Maybe String
  , schemeRedirect :: Boolean
  , params :: ParamMap
  , mapping :: Array (Tuple String ParamMapping)
  }

data MatchResult
  = Matched RouteMatch
  | Redirected RedirectMatch
  | MethodNotAllowed (Array String)
  | ResourceNotFound String
  | NoConfiguration

derive instance eqMatchResult :: Eq MatchResult

data CompileError
  = EmptyRequirement String
  | DuplicateVariable String String
  | DigitVariableName String String
  | VariableTooLong String String
  | ReservedParameter String String
  | ReservedMappedParameter String String String
  | RedirectTargetOverride String String
  | Utf8Required String
  | SelfAlias String
  | InvalidRegex String String

derive instance eqCompileError :: Eq CompileError

data GenerateError
  = RouteNotFound String
  | CircularAlias String (Array String)
  | MissingMandatoryParameters String (Array String)
  | InvalidParameter String String String String

derive instance eqGenerateError :: Eq GenerateError

defaultContext :: RequestContext
defaultContext =
  { baseUrl: ""
  , method: "GET"
  , host: "localhost"
  , scheme: "http"
  , httpPort: 80
  , httpsPort: 443
  , pathInfo: "/"
  , parameters: []
  }

makeContext :: String -> String -> String -> String -> Int -> Int -> String -> ParamMap -> RequestContext
makeContext baseUrl method host scheme httpPort httpsPort pathInfo parameters =
  { baseUrl: trimTrailingSlashes baseUrl
  , method: asciiToUpper method
  , host: asciiToLower host
  , scheme: asciiToLower scheme
  , httpPort
  , httpsPort
  , pathInfo
  , parameters
  }

-- | Association-list helpers preserving exact PHP insertion order and
-- | avoiding Ord String comparisons across backends.

lookupAssoc :: forall v. String -> Array (Tuple String v) -> Maybe v
lookupAssoc key arr = go 0
  where
  len = Array.length arr
  go i
    | i >= len = Nothing
    | otherwise = case Array.index arr i of
        Just (Tuple k v) -> if k == key then Just v else go (i + 1)
        Nothing -> Nothing

hasKeyAssoc :: forall v. String -> Array (Tuple String v) -> Boolean
hasKeyAssoc key arr = isJust (lookupAssoc key arr)

setAssoc :: forall v. String -> v -> Array (Tuple String v) -> Array (Tuple String v)
setAssoc key val arr =
  case findKeyIndex key arr of
    Just idx -> case Array.updateAt idx (Tuple key val) arr of
      Just updated -> updated
      Nothing -> arr
    Nothing -> Array.snoc arr (Tuple key val)

findKeyIndex :: forall v. String -> Array (Tuple String v) -> Maybe Int
findKeyIndex key arr = go 0
  where
  len = Array.length arr
  go i
    | i >= len = Nothing
    | otherwise = case Array.index arr i of
        Just (Tuple k _) -> if k == key then Just i else go (i + 1)
        Nothing -> Nothing

removeAssoc :: forall v. String -> Array (Tuple String v) -> Array (Tuple String v)
removeAssoc key = Array.filter (\(Tuple k _) -> k /= key)

mergeAssoc :: forall v. Array (Tuple String v) -> Array (Tuple String v) -> Array (Tuple String v)
mergeAssoc base overrides =
  foldl (\acc (Tuple k v) -> setAssoc k v acc) base overrides

diffKeysAssoc :: forall a b. Array (Tuple String a) -> Array (Tuple String b) -> Array (Tuple String a)
diffKeysAssoc xs ys =
  Array.filter (\(Tuple k _) -> not (hasKeyAssoc k ys)) xs

lookupQueryAssoc :: String -> Array (Tuple String QueryValue) -> Maybe QueryValue
lookupQueryAssoc = lookupAssoc

setQueryAssoc :: String -> QueryValue -> Array (Tuple String QueryValue) -> Array (Tuple String QueryValue)
setQueryAssoc = setAssoc

mergeQueryAssoc :: Array (Tuple String QueryValue) -> Array (Tuple String QueryValue) -> Array (Tuple String QueryValue)
mergeQueryAssoc = mergeAssoc

-- | RouteCollection operations matching Symfony RouteCollection semantics.

emptyCollection :: RouteCollection
emptyCollection = { entries: [], aliases: [] }

addRoute :: String -> Route -> RouteCollection -> RouteCollection
addRoute name r = addRouteWithPriority name r 0

addRouteWithPriority :: String -> Route -> Int -> RouteCollection -> RouteCollection
addRouteWithPriority name r priority col =
  { entries: Array.snoc (Array.filter (\e -> e.name /= name) col.entries) { name, route: r, priority }
  , aliases: removeAssoc name col.aliases
  }

removeRoute :: String -> RouteCollection -> RouteCollection
removeRoute name col =
  let
    existed = Array.any (\e -> e.name == name) col.entries
    entries' = Array.filter (\e -> e.name /= name) col.entries
    aliases1 = removeAssoc name col.aliases
    aliases' = if existed then Array.filter (\(Tuple _ target) -> target /= name) aliases1 else aliases1
  in
    { entries: entries', aliases: aliases' }

addAlias :: String -> String -> RouteCollection -> Either CompileError RouteCollection
addAlias name target col
  | name == target = Left (SelfAlias name)
  | otherwise =
      Right
        { entries: Array.filter (\e -> e.name /= name) col.entries
        , aliases: setAssoc name target col.aliases
        }

addCollection :: RouteCollection -> RouteCollection -> RouteCollection
addCollection base added =
  let
    sortedAdded = allRoutes added
    withEntries = foldl (\c e -> addRouteWithPriority e.name e.route e.priority c) base sortedAdded
  in
    foldl
      (\c (Tuple k target) ->
        { entries: Array.filter (\e -> e.name /= k) c.entries
        , aliases: setAssoc k target c.aliases
        }
      )
      withEntries
      added.aliases

-- | Return all routes sorted stably by descending priority (exact PHP 8 uksort order).
allRoutes :: RouteCollection -> Array RouteEntry
allRoutes col =
  let
    hasPriority = Array.any (\e -> e.priority /= 0) col.entries
  in
    if not hasPriority then
      col.entries
    else
      let
        indexed = Array.mapWithIndex Tuple col.entries
        cmp (Tuple i1 e1) (Tuple i2 e2) =
          case compare e2.priority e1.priority of
            EQ -> compare i1 i2
            ord -> ord
      in
        map snd (Array.sortBy cmp indexed)

lookupRouteEntry :: String -> RouteCollection -> Maybe RouteEntry
lookupRouteEntry name col = go 0
  where
  len = Array.length col.entries
  go i
    | i >= len = Nothing
    | otherwise = case Array.index col.entries i of
        Just e -> if e.name == name then Just e else go (i + 1)
        Nothing -> Nothing

resolveRoute :: String -> RouteCollection -> Either GenerateError (Tuple String Route)
resolveRoute startName col = go startName []
  where
  go current visited =
    case lookupAssoc current col.aliases of
      Just target ->
        case Array.elemIndex current visited of
          Just idx ->
            let
              cyclePath = Array.snoc (Array.slice idx (Array.length visited) visited) current
            in
              Left (CircularAlias current cyclePath)
          Nothing -> go target (Array.snoc visited current)
      Nothing ->
        case lookupRouteEntry current col of
          Just e -> Right (Tuple current e.route)
          Nothing -> Left (RouteNotFound startName)

-- | Pure ASCII string utilities matching PHP semantics across all backends.

asciiToLower :: String -> String
asciiToLower s =
  let
    len = CU.length s
  in
    if not (hasAsciiUpper s len) then s
    else CU.fromCharArray (map lowerChar (CU.toCharArray s))
  where
  hasAsciiUpper str n = go 0
    where
    go i
      | i >= n = false
      | otherwise = case CU.charAt i str of
          Just c ->
            let code = toCharCode c
            in if code >= 65 && code <= 90 then true else go (i + 1)
          Nothing -> false
  lowerChar c =
    let code = toCharCode c
    in if code >= 65 && code <= 90 then fromMaybe c (fromCharCode (code + 32)) else c

asciiToUpper :: String -> String
asciiToUpper s =
  let
    len = CU.length s
  in
    if not (hasAsciiLower s len) then s
    else CU.fromCharArray (map upperChar (CU.toCharArray s))
  where
  hasAsciiLower str n = go 0
    where
    go i
      | i >= n = false
      | otherwise = case CU.charAt i str of
          Just c ->
            let code = toCharCode c
            in if code >= 97 && code <= 122 then true else go (i + 1)
          Nothing -> false
  upperChar c =
    let code = toCharCode c
    in if code >= 97 && code <= 122 then fromMaybe c (fromCharCode (code - 32)) else c

isPhpTrimChar :: Int -> Boolean
isPhpTrimChar c = c == 32 || c == 9 || c == 10 || c == 13 || c == 11 || c == 0

trimPhp :: String -> String
trimPhp s =
  let
    len = CU.length s
    start = scanLeft 0 len
    end = scanRight len start
  in
    if start == 0 && end == len then s
    else if start >= end then ""
    else CU.slice start end s
  where
  scanLeft i n
    | i >= n = n
    | otherwise = case CU.charAt i s of
        Just c -> if isPhpTrimChar (toCharCode c) then scanLeft (i + 1) n else i
        Nothing -> n
  scanRight i lo
    | i <= lo = lo
    | otherwise = case CU.charAt (i - 1) s of
        Just c -> if isPhpTrimChar (toCharCode c) then scanRight (i - 1) lo else i
        Nothing -> lo

trimLeadingSlashes :: String -> String
trimLeadingSlashes s =
  let
    len = CU.length s
    start = scan 0 len
  in
    if start == 0 then s
    else CU.slice start len s
  where
  scan i n
    | i >= n = n
    | otherwise = case CU.charAt i s of
        Just c -> if toCharCode c == 47 then scan (i + 1) n else i
        Nothing -> n

trimTrailingSlashes :: String -> String
trimTrailingSlashes s =
  let
    len = CU.length s
    end = scan len
  in
    if end == len then s
    else CU.slice 0 end s
  where
  scan i
    | i <= 0 = 0
    | otherwise = case CU.charAt (i - 1) s of
        Just c -> if toCharCode c == 47 then scan (i - 1) else i
        Nothing -> 0

showCompileError :: CompileError -> String
showCompileError = case _ of
  EmptyRequirement k -> "EmptyRequirement:" <> k
  DuplicateVariable p v -> "DuplicateVariable:" <> v <> ":" <> p
  DigitVariableName p v -> "DigitVariableName:" <> v <> ":" <> p
  VariableTooLong p v -> "VariableTooLong:" <> v <> ":" <> p
  ReservedParameter p v -> "ReservedParameter:" <> v <> ":" <> p
  ReservedMappedParameter p v attr -> "ReservedMappedParameter:" <> v <> "->" <> attr <> ":" <> p
  RedirectTargetOverride p v -> "RedirectTargetOverride:" <> v <> ":" <> p
  Utf8Required msg -> "Utf8Required:" <> msg
  SelfAlias n -> "SelfAlias:" <> n
  InvalidRegex pat msg -> "InvalidRegex:" <> pat <> ":" <> msg

showGenerateError :: GenerateError -> String
showGenerateError = case _ of
  RouteNotFound n -> "RouteNotFound:" <> n
  CircularAlias n path -> "CircularAlias:" <> n <> ":" <> joinWith " -> " path
  MissingMandatoryParameters n ps -> "MissingMandatoryParameters:" <> n <> ":" <> joinWith "," ps
  InvalidParameter n p reason given -> "InvalidParameter:" <> n <> ":" <> p <> ":" <> reason <> ":" <> given

showMatchResult :: MatchResult -> String
showMatchResult = case _ of
  Matched m ->
    "MATCH " <> m.routeName <> " {" <> formatParams m.params <> "}"
  Redirected r ->
    "REDIRECT " <> r.path <> " route=" <> r.routeName
      <> " scheme=" <> (case r.scheme of
            Nothing -> "null"
            Just s -> s)
      <> " scheme_redirect=" <> (if r.schemeRedirect then "true" else "false")
      <> " {" <> formatParams r.params <> "}"
  MethodNotAllowed ms ->
    "405 [" <> joinWith "," ms <> "]"
  ResourceNotFound p ->
    "404 " <> p
  NoConfiguration ->
    "NO_CONFIG"

formatParams :: ParamMap -> String
formatParams ps =
  joinWith ", " (map fmt ps)
  where
  fmt (Tuple k mv) = case mv of
    Nothing -> k <> "=null"
    Just v -> k <> "=" <> v

joinWith :: String -> Array String -> String
joinWith sep arr = go 0 ""
  where
  len = Array.length arr
  go i acc
    | i >= len = acc
    | otherwise = case Array.index arr i of
        Just s -> go (i + 1) (if i == 0 then s else acc <> sep <> s)
        Nothing -> acc
