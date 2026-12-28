module Symfony.Routing.Generator
  ( GenerateOptions
  , defaultGenerateOptions
  , generateUrl
  , generateUrlWith
  , getRelativePath
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), isJust)
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Symfony.Routing.Compiler (CompiledRoute, CompiledToken(..), compileRoute)
import Symfony.Routing.Encoding (encodeDotSegments, encodePath, encodeQueryFragment, hasForbiddenHostChar, hasParamDotSegment, httpBuildQuery, stringToCodePoints, stringToUtf8Bytes)
import Symfony.Routing.Matcher (CompiledRouter)
import Symfony.Routing.Regex (matchFull)
import Symfony.Routing.Types (GenerateError(..), ParamMap, QueryValue(..), ReferenceType(..), RequestContext, Route, RouteCollection, StrictMode(..), hasKeyAssoc, lookupAssoc, mergeAssoc, mergeQueryAssoc, removeAssoc, resolveRoute, setAssoc, setQueryAssoc)

type GenerateOptions =
  { referenceType :: ReferenceType
  , strictMode :: StrictMode
  , defaultLocale :: Maybe String
  , queryParams :: Array (Tuple String QueryValue)
  }

defaultGenerateOptions :: GenerateOptions
defaultGenerateOptions =
  { referenceType: AbsolutePath
  , strictMode: Strict
  , defaultLocale: Nothing
  , queryParams: []
  }

generateUrl :: CompiledRouter -> RequestContext -> String -> ParamMap -> Either GenerateError String
generateUrl router ctx name params =
  generateUrlWith router ctx name params defaultGenerateOptions

generateUrlWith
  :: CompiledRouter
  -> RequestContext
  -> String
  -> ParamMap
  -> GenerateOptions
  -> Either GenerateError String
generateUrlWith router ctx name params opts = do
  resolved <- resolveLocalizedRoute router.collection ctx name params opts.defaultLocale
  cr <- case lookupAssoc resolved.targetName router.compiledByName of
    Just existing -> Right existing
    Nothing -> case compileRoute resolved.route of
      Left _ -> Left (RouteNotFound name)
      Right compiled -> Right compiled
  let r = cr.route
  let isLocRoute = resolved.isLocalized
  let
    params' =
      if isLocRoute then
        case lookupAssoc "_locale" r.defaults of
          Just (Just loc) ->
            if Array.elem "_locale" cr.variables then
              setAssoc "_locale" (Just loc) params
            else
              removeAssoc "_locale" params
          _ -> params
      else params
  doGenerate name cr ctx params' opts

type ResolvedRoute =
  { targetName :: String
  , route :: Route
  , isLocalized :: Boolean
  }

resolveLocalizedRoute
  :: RouteCollection
  -> RequestContext
  -> String
  -> ParamMap
  -> Maybe String
  -> Either GenerateError ResolvedRoute
resolveLocalizedRoute col ctx name params defaultLocale =
  let
    rawLoc = case lookupAssoc "_locale" params of
      Just (Just loc) -> Just loc
      _ -> case lookupAssoc "_locale" ctx.parameters of
        Just (Just loc) -> Just loc
        _ -> Nothing
    localeOpt = case rawLoc of
      Just loc | loc /= "" && loc /= "0" -> Just loc
      _ -> defaultLocale
  in
    case localeOpt of
      Just startLocale -> do
        mFound <- findLocalized startLocale
        case mFound of
          Just found -> Right found
          Nothing -> fallbackPlain
      Nothing -> fallbackPlain
  where
  findLocalized loc =
    let candidateName = name <> "." <> loc
    in
      case resolveRoute candidateName col of
        Right (Tuple targetName r) ->
          let
            isCanonMatch = lookupAssoc "_canonical_route" r.defaults == Just (Just name)
            isAliasLocMatch = hasKeyAssoc candidateName col.aliases && lookupAssoc "_locale" r.defaults == Just (Just loc)
          in
            if isCanonMatch || isAliasLocMatch then
              Right (Just { targetName, route: r, isLocalized: true })
            else
              tryFallbackLocale loc
        Left (RouteNotFound _) -> tryFallbackLocale loc
        Left err -> Left err

  tryFallbackLocale loc =
    case CU.indexOf (Pattern "_") loc of
      Just idx -> findLocalized (CU.slice 0 idx loc)
      Nothing -> Right Nothing

  fallbackPlain = do
    Tuple targetName r <- resolveRoute name col
    let
      isLoc = case lookupAssoc "_locale" r.defaults of
        Just (Just loc) ->
          isJust (lookupAssoc "_canonical_route" r.defaults)
            || (hasKeyAssoc name col.aliases && endsWithSuffix name ("." <> loc))
        _ -> false
    Right { targetName, route: r, isLocalized: isLoc }

endsWithSuffix :: String -> String -> Boolean
endsWithSuffix s suf =
  let
    sLen = CU.length s
    sufLen = CU.length suf
  in
    sLen >= sufLen && CU.slice (sLen - sufLen) sLen s == suf

doGenerate
  :: String
  -> CompiledRoute
  -> RequestContext
  -> ParamMap
  -> GenerateOptions
  -> Either GenerateError String
doGenerate name cr ctx params opts = do
  let r = cr.route
  let mergedParams = mergeAssoc (mergeAssoc r.defaults ctx.parameters) params
  -- Mandatory parameter check
  let missing = Array.filter (\v -> not (hasKeyAssoc v mergedParams)) cr.variables
  when (not (Array.null missing)) do
    Left (MissingMandatoryParameters name missing)
  -- Build path from reversed tokens (right-to-left)
  pathRes <- buildPathFromTokens name cr.tokens r.defaults mergedParams opts.strictMode
  case pathRes of
    Nothing -> Right "" -- NonStrict mode suppressed error
    Just rawUrl0 -> do
      let rawUrl = if rawUrl0 == "" then "/" else rawUrl0
      let encodedUrl = encodeDotSegments (encodePath rawUrl)
      -- Host and scheme handling
      let reqSchemes = r.schemes
      let
        schemeStep =
          if not (Array.null reqSchemes) && not (Array.elem ctx.scheme reqSchemes) then
            { refType: AbsoluteUrl
            , scheme: case Array.index reqSchemes 0 of
                Just s -> s
                Nothing -> ctx.scheme
            }
          else
            { refType: opts.referenceType
            , scheme: ctx.scheme
            }
      hostRes <-
        if Array.null cr.hostTokens then
          Right (Just { host: ctx.host, refType: schemeStep.refType })
        else do
          builtHost <- buildHostFromTokens name cr.hostTokens mergedParams opts.strictMode
          case builtHost of
            Nothing -> Right Nothing
            Just routeHost ->
              let
                refType' =
                  if routeHost /= ctx.host && schemeStep.refType /= AbsoluteUrl then
                    NetworkPath
                  else
                    schemeStep.refType
              in
                Right (Just { host: routeHost, refType: refType' })
      case hostRes of
        Nothing -> Right "" -- NonStrict host error
        Just hr -> do
          let
            schemeAuthority =
              if hr.refType == AbsoluteUrl || hr.refType == NetworkPath then
                if hr.host /= "" || (schemeStep.scheme /= "" && schemeStep.scheme /= "http" && schemeStep.scheme /= "https") then
                  let
                    port =
                      if schemeStep.scheme == "http" && ctx.httpPort /= 80 then
                        ":" <> show ctx.httpPort
                      else if schemeStep.scheme == "https" && ctx.httpsPort /= 443 then
                        ":" <> show ctx.httpsPort
                      else ""
                    prefix =
                      if hr.refType == NetworkPath || schemeStep.scheme == "" then "//"
                      else schemeStep.scheme <> "://"
                  in
                    prefix <> hr.host <> port
                else ""
              else ""
          let
            urlWithAuthority =
              if hr.refType == RelativePath then
                getRelativePath ctx.pathInfo encodedUrl
              else
                let
                  joined = schemeAuthority <> ctx.baseUrl <> encodedUrl
                in
                  if schemeAuthority == "" && CU.take 2 joined == "//" then
                    "/%2F" <> CU.drop 2 joined
                  else
                    joined
          -- Extra query parameters and _fragment
          let
            extraFromParams =
              foldl
                (\acc (Tuple k mv) ->
                  if Array.elem k cr.variables then acc
                  else
                    case lookupAssoc k r.defaults of
                      Just defVal | phpLooseEqParam defVal mv -> acc
                      _ ->
                        case mv of
                          Nothing -> setQueryAssoc k QNull acc
                          Just v -> setQueryAssoc k (QScalar v) acc
                )
                []
                params
          let
            mergedExtra0 =
              if Array.null r.defaultQuery && Array.null opts.queryParams then
                extraFromParams
              else
                mergeQueryAssoc (mergeQueryAssoc r.defaultQuery extraFromParams) opts.queryParams
          let
            defaultFrag = case lookupAssoc "_fragment" r.defaults of
              Just (Just f) -> f
              _ -> ""
          let
            fragAndExtra = case lookupAssoc "_fragment" mergedExtra0 of
              Just (QScalar f) -> { frag: f, extra: removeAssoc "_fragment" mergedExtra0 }
              Just QNull -> { frag: defaultFrag, extra: removeAssoc "_fragment" mergedExtra0 }
              _ -> { frag: defaultFrag, extra: mergedExtra0 }
          let
            queryStr = httpBuildQuery fragAndExtra.extra
            withQuery =
              if queryStr /= "" then urlWithAuthority <> "?" <> queryStr
              else urlWithAuthority
            finalUrl =
              if fragAndExtra.frag /= "" then
                withQuery <> "#" <> encodeQueryFragment fragAndExtra.frag
              else
                withQuery
          Right finalUrl

buildPathFromTokens
  :: String
  -> Array CompiledToken
  -> ParamMap
  -> ParamMap
  -> StrictMode
  -> Either GenerateError (Maybe String)
buildPathFromTokens routeName tokens defaults mergedParams strictMode =
  go 0 "" true
  where
  n = Array.length tokens
  go i url optional
    | i >= n = Right (Just url)
    | otherwise = case Array.index tokens i of
        Nothing -> Right (Just url)
        Just (TextToken tt) ->
          go (i + 1) (tt.text <> url) false
        Just (VarToken vt) ->
          let
            varName = vt.name
            hasDef = hasKeyAssoc varName defaults
            mParamVal = case lookupAssoc varName mergedParams of
              Just mv -> mv
              Nothing -> Nothing
            mDefVal = case lookupAssoc varName defaults of
              Just mv -> mv
              Nothing -> Nothing
            shouldInclude =
              not optional
                || vt.important
                || not hasDef
                || (case mParamVal of
                      Nothing -> false
                      Just pv ->
                        let
                          defStr = case mDefVal of
                            Nothing -> ""
                            Just dv -> dv
                        in
                          pv /= defStr)
          in
            if not shouldInclude then
              go (i + 1) url optional
            else
              let
                valStr = case mParamVal of
                  Just v -> v
                  Nothing -> ""
                decodedVal = replacePct2F valStr
                reqOk =
                  if strictMode == Unchecked then true
                  else
                    let units = if vt.utf8 then stringToCodePoints decodedVal else stringToUtf8Bytes decodedVal
                    in matchFull vt.genMatcher units
              in
                if not reqOk then
                  case strictMode of
                    Strict -> Left (InvalidParameter routeName varName vt.regex valStr)
                    NonStrict -> Right Nothing
                    Unchecked -> go (i + 1) (vt.separator <> valStr <> url) false
                else
                  let
                    firstUrlSeg = takeBeforeSlash (replacePct2F url)
                    dotRisk = (isJust (CU.indexOf (Pattern ".") decodedVal) || isJust (CU.indexOf (Pattern "/") decodedVal))
                      && hasParamDotSegment (vt.separator <> decodedVal <> firstUrlSeg)
                  in
                    if dotRisk then
                      case strictMode of
                        Strict -> Left (InvalidParameter routeName varName "dot-segment" valStr)
                        _ -> Right Nothing
                    else
                      go (i + 1) (vt.separator <> valStr <> url) false

buildHostFromTokens
  :: String
  -> Array CompiledToken
  -> ParamMap
  -> StrictMode
  -> Either GenerateError (Maybe String)
buildHostFromTokens routeName tokens mergedParams strictMode =
  go 0 ""
  where
  n = Array.length tokens
  go i hostAcc
    | i >= n = Right (Just hostAcc)
    | otherwise = case Array.index tokens i of
        Nothing -> Right (Just hostAcc)
        Just (TextToken tt) ->
          go (i + 1) (tt.text <> hostAcc)
        Just (VarToken vt) ->
          let
            valStr = case lookupAssoc vt.name mergedParams of
              Just (Just v) -> v
              _ -> ""
            reqOk =
              if strictMode == Unchecked then true
              else
                let units = if vt.utf8 then stringToCodePoints valStr else stringToUtf8Bytes valStr
                in matchFull vt.genMatcher units
          in
            if not reqOk then
              case strictMode of
                Strict -> Left (InvalidParameter routeName vt.name vt.regex valStr)
                NonStrict -> Right Nothing
                Unchecked -> go (i + 1) (vt.separator <> valStr <> hostAcc)
            else if hasForbiddenHostChar valStr then
              case strictMode of
                Strict -> Left (InvalidParameter routeName vt.name "forbidden-host-char" valStr)
                _ -> Right Nothing
            else
              go (i + 1) (vt.separator <> valStr <> hostAcc)

replacePct2F :: String -> String
replacePct2F s =
  case CU.indexOf (Pattern "%2F") s of
    Nothing -> s
    Just _ -> go 0 ""
  where
  len = CU.length s
  go i acc =
    let rem = CU.slice i len s
    in
      case CU.indexOf (Pattern "%2F") rem of
        Nothing -> acc <> rem
        Just idx -> go (i + idx + 3) (acc <> CU.slice 0 idx rem <> "/")

takeBeforeSlash :: String -> String
takeBeforeSlash s =
  case CU.indexOf (Pattern "/") s of
    Nothing -> s
    Just idx -> CU.slice 0 idx s

-- | Exact Symfony UrlGenerator::getRelativePath($basePath, $targetPath).
getRelativePath :: String -> String -> String
getRelativePath basePath targetPath
  | basePath == targetPath = ""
  | otherwise =
      let
        stripLead p = if CU.take 1 p == "/" then CU.drop 1 p else p
        srcAll = splitSlash (stripLead basePath)
        tgtAll = splitSlash (stripLead targetPath)
        srcDirs0 = Array.slice 0 (max 0 (Array.length srcAll - 1)) srcAll
        tgtDirs0 = Array.slice 0 (max 0 (Array.length tgtAll - 1)) tgtAll
        tgtFile = case Array.last tgtAll of
          Just f -> f
          Nothing -> ""
        common = countCommonDirs srcDirs0 tgtDirs0
        remSrcCount = Array.length srcDirs0 - common
        remTgtDirs = Array.snoc (Array.slice common (Array.length tgtDirs0) tgtDirs0) tgtFile
        ups = repeatUp remSrcCount
        path = ups <> joinSlash remTgtDirs
        needsDotSlash =
          path == ""
            || (case CU.charAt 0 path of
                  Just c ->
                    let code = toCharCode c
                    in code == 47 || code == 92 || code <= 32
                  Nothing -> true)
            || (case CU.indexOf (Pattern ":") path of
                  Nothing -> false
                  Just colonPos ->
                    case CU.indexOf (Pattern "/") path of
                      Nothing -> true
                      Just slashPos -> colonPos < slashPos)
      in
        if needsDotSlash then "./" <> path else path

countCommonDirs :: Array String -> Array String -> Int
countCommonDirs a b = go 0 (min (Array.length a) (Array.length b))
  where
  go i lim
    | i >= lim = i
    | otherwise = case Array.index a i, Array.index b i of
        Just sa, Just sb | sa == sb -> go (i + 1) lim
        _, _ -> i

repeatUp :: Int -> String
repeatUp n = go n ""
  where
  go k acc
    | k <= 0 = acc
    | otherwise = go (k - 1) (acc <> "../")

phpLooseEqParam :: Maybe String -> Maybe String -> Boolean
phpLooseEqParam a b = case a, b of
  Nothing, Nothing -> true
  Nothing, Just "" -> true
  Just "", Nothing -> true
  Just x, Just y -> x == y
  _, _ -> false

splitSlash :: String -> Array String
splitSlash s = ST.run do
  out <- STArray.new
  let len = CU.length s
  startRef <- STRef.new 0
  ST.for 0 len \i ->
    case CU.charAt i s of
      Just c | toCharCode c == 47 -> do
        st <- STRef.read startRef
        void (STArray.push (CU.slice st i s) out)
        void (STRef.write (i + 1) startRef)
      _ -> pure unit
  stFinal <- STRef.read startRef
  void (STArray.push (CU.slice stFinal len s) out)
  STArray.unsafeFreeze out

joinSlash :: Array String -> String
joinSlash arr = go 0 ""
  where
  len = Array.length arr
  go i acc
    | i >= len = acc
    | otherwise = case Array.index arr i of
        Just s -> go (i + 1) (if i == 0 then s else acc <> "/" <> s)
        Nothing -> acc
