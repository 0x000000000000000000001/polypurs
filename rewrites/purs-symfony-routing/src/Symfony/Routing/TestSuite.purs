module Symfony.Routing.TestSuite
  ( TestOutcome
  , SuiteReport
  , runAllTests
  , runParityReport
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Int.Bits ((.&.))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Symfony.Routing (GenerateOptions, MatchResult(..), ParamMapping(..), QueryValue(..), ReferenceType(..), RequestContext, Route, RouteCollection, StrictMode(..), addAlias, addCollection, addCollectionNamePrefix, addCollectionPrefix, addRoute, addRouteWithPriority, compileRoute, compileRouter, defaultContext, defaultGenerateOptions, emptyCollection, encodePath, generateUrl, generateUrlWith, getRelativePath, hashString, makeContext, matchPath, matchPathRedirectable, rawUrlDecode, removeRoute, route, routerStats, setCollectionHost, showCompileError, showGenerateError, showMatchResult, stringToUtf8Bytes, withDefault, withDefaultQuery, withDefaults, withHost, withMethods, withNullDefault, withRequirement, withRequirements, withSchemes, withUtf8)
import Symfony.Routing.Fixtures (buildLargeSuite)

type TestOutcome =
  { name :: String
  , passed :: Boolean
  , detail :: String
  }

type SuiteReport =
  { total :: Int
  , passed :: Int
  , failed :: Int
  , failures :: Array TestOutcome
  , traceLines :: Array String
  , digest :: Int
  }

checkEq :: forall a. Eq a => String -> a -> a -> (a -> String) -> TestOutcome
checkEq name expected actual fmt =
  if expected == actual then
    { name, passed: true, detail: fmt actual }
  else
    { name, passed: false, detail: "EXPECTED [" <> fmt expected <> "] GOT [" <> fmt actual <> "]" }

checkStr :: String -> String -> String -> TestOutcome
checkStr name expected actual = checkEq name expected actual identity

checkBool :: String -> Boolean -> TestOutcome
checkBool name ok = { name, passed: ok, detail: if ok then "true" else "false" }

checkMatch :: String -> RouteCollection -> RequestContext -> String -> Boolean -> String -> TestOutcome
checkMatch name col ctx path redirectable expected =
  case compileRouter col of
    Left err ->
      { name, passed: false, detail: "COMPILE_ERR: " <> showCompileError err }
    Right router ->
      let
        res = if redirectable then matchPathRedirectable router ctx path else matchPath router ctx path
      in
        checkStr name expected (showMatchResult res)

checkGen :: String -> RouteCollection -> RequestContext -> String -> Array (Tuple String (Maybe String)) -> GenerateOptions -> String -> TestOutcome
checkGen name col ctx rName params opts expected =
  case compileRouter col of
    Left err ->
      { name, passed: false, detail: "COMPILE_ERR: " <> showCompileError err }
    Right router ->
      let
        out = case generateUrlWith router ctx rName params opts of
          Right u -> "OK " <> u
          Left e -> "ERR " <> showGenerateError e
      in
        checkStr name expected out

singleCol :: String -> Route -> RouteCollection
singleCol n r = addRoute n r emptyCollection

runAllTests :: SuiteReport
runAllTests =
  let
    allOutcomes =
      compilerTests
        <> matcherTests
        <> redirectTests
        <> generatorTests
        <> relativePathTests
        <> large500Tests
        <> roundTripTests
        <> hardeningRegressionTests
    total = Array.length allOutcomes
    failures = Array.filter (\o -> not o.passed) allOutcomes
    failed = Array.length failures
    passed = total - failed
    traceLines = map (\o -> o.name <> " => " <> o.detail) allOutcomes
    digest = foldl (\acc line -> (acc * 31 + hashString line) .&. 0x1FFFFFFF) 5381 traceLines
  in
    { total, passed, failed, failures, traceLines, digest }

runParityReport :: Array String
runParityReport = (runAllTests).traceLines

-- =========================================================================
-- 1. RouteCompiler Conformance Tests (28 tests)
-- =========================================================================

checkCompileSummary :: String -> Route -> String -> TestOutcome
checkCompileSummary name r expected =
  let
    actual = case compileRoute r of
      Left e -> "ERR " <> showCompileError e
      Right cr ->
        "OK prefix=" <> cr.staticPrefix
          <> " regex=" <> cr.regex
          <> " vars=[" <> joinComma cr.pathVariables <> "]"
          <> " hvars=[" <> joinComma cr.hostVariables <> "]"
  in
    checkStr name expected actual

joinComma :: Array String -> String
joinComma arr = go 0 ""
  where
  n = Array.length arr
  go i acc
    | i >= n = acc
    | otherwise = case Array.index arr i of
        Just s -> go (i + 1) (if i == 0 then s else acc <> "," <> s)
        Nothing -> acc

compilerTests :: Array TestOutcome
compilerTests =
  [ checkCompileSummary "compiler_static"
      (route "/foo")
      "OK prefix=/foo regex={^/foo$}sD vars=[] hvars=[]"
  , checkCompileSummary "compiler_single_var"
      (route "/foo/{bar}")
      "OK prefix=/foo regex={^/foo/(?P<bar>[^/]++)$}sD vars=[bar] hvars=[]"
  , checkCompileSummary "compiler_optional_var"
      (route "/foo/{bar}" # withDefault "bar" "bar")
      "OK prefix=/foo regex={^/foo(?:/(?P<bar>[^/]++))?$}sD vars=[bar] hvars=[]"
  , checkCompileSummary "compiler_multi_vars"
      (route "/foo/{bar}/{foobar}")
      "OK prefix=/foo regex={^/foo/(?P<bar>[^/]++)/(?P<foobar>[^/]++)$}sD vars=[bar,foobar] hvars=[]"
  , checkCompileSummary "compiler_multi_optional"
      (route "/foo/{bar}/{foobar}" # withDefault "bar" "bar" # withDefault "foobar" "")
      "OK prefix=/foo regex={^/foo(?:/(?P<bar>[^/]++)(?:/(?P<foobar>[^/]++))?)?$}sD vars=[bar,foobar] hvars=[]"
  , checkCompileSummary "compiler_partial_defaults"
      (route "/foo/{bar}/{foobar}" # withDefault "bar" "bar")
      "OK prefix=/foo regex={^/foo/(?P<bar>[^/]++)/(?P<foobar>[^/]++)$}sD vars=[bar,foobar] hvars=[]"
  , checkCompileSummary "compiler_optional_first"
      (route "/{bar}" # withDefault "bar" "bar")
      "OK prefix= regex={^/(?P<bar>[^/]++)?$}sD vars=[bar] hvars=[]"
  , checkCompileSummary "compiler_req_zero"
      (route "/{bar}" # withNullDefault "bar" # withRequirement "bar" "0")
      "OK prefix= regex={^/(?P<bar>0)?$}sD vars=[bar] hvars=[]"
  , checkCompileSummary "compiler_capturing_to_noncapturing"
      (route "/{bar}" # withDefault "bar" "bar" # withRequirement "bar" "(foo|bar)")
      "OK prefix= regex={^/(?P<bar>(?:foo|bar))?$}sD vars=[bar] hvars=[]"
  , checkCompileSummary "compiler_named_groups_to_noncapturing"
      (route "/{a}/{b}/{c}" # withRequirements [ Tuple "a" "(?<x>[a-z]+)", Tuple "b" "(?P<y>\\d+)", Tuple "c" "(?'z'foo|bar)" ])
      "OK prefix= regex={^/(?P<a>(?:[a-z]+))/(?P<b>(?:\\d+))/(?P<c>(?:foo|bar))$}sD vars=[a,b,c] hvars=[]"
  , checkCompileSummary "compiler_only_optional"
      (route "/{foo}/{bar}" # withDefault "foo" "foo" # withDefault "bar" "bar")
      "OK prefix= regex={^/(?:(?P<foo>[^/]++)(?:/(?P<bar>[^/]++))?)?$}sD vars=[foo,bar] hvars=[]"
  , checkCompileSummary "compiler_dash_separator"
      (route "/foo-{bar}")
      "OK prefix=/foo- regex={^/foo\\-(?P<bar>[^/]++)$}sD vars=[bar] hvars=[]"
  , checkCompileSummary "compiler_nested_braces"
      (route "/{static{var}static}")
      "OK prefix=/{static regex={^/\\{static(?P<var>[^/]+)static\\}$}sD vars=[var] hvars=[]"
  , checkCompileSummary "compiler_adjacent_vars"
      (route "/{w}{x}{y}{z}.{_format}" # withDefault "z" "default-z" # withDefault "_format" "html" # withRequirement "y" "(y|Y)")
      "OK prefix= regex={^/(?P<w>[^/\\.]+)(?P<x>[^/\\.]+)(?P<y>(?:y|Y))(?:(?P<z>[^/\\.]++)(?:\\.(?P<_format>[^/]++))?)?$}sD vars=[w,x,y,z,_format] hvars=[]"
  , checkCompileSummary "compiler_format"
      (route "/foo/{bar}.{_format}")
      "OK prefix=/foo regex={^/foo/(?P<bar>[^/\\.]++)\\.(?P<_format>[^/]++)$}sD vars=[bar,_format] hvars=[]"
  , checkCompileSummary "compiler_utf8_explicit"
      (route "/{bar}" # withNullDefault "bar" # withRequirement "bar" "." # withUtf8 true)
      "OK prefix= regex={^/(?P<bar>.)?$}sDu vars=[bar] hvars=[]"
  , checkCompileSummary "compiler_inline_req_default_important"
      (route "/post/{!id<\\d+>?1}/{slug<[a-z-]+>?hello}")
      "OK prefix=/post regex={^/post/(?P<id>\\d+)(?:/(?P<slug>[a-z-]+))?$}sD vars=[id,slug] hvars=[]"
  , checkCompileSummary "compiler_localized_inline"
      (route "/{_locale}/admin" # withDefault "_locale" "en" # withDefault "_canonical_route" "admin" # withRequirement "_locale" "en")
      "OK prefix=/en/admin regex={^/en/admin$}sD vars=[] hvars=[]"
  , checkCompileSummary "compiler_sanitize_anchors"
      (route "/item/{id}" # withRequirement "id" "^\\A\\d+$")
      "OK prefix=/item regex={^/item/(?P<id>\\A\\d+)$}sD vars=[id] hvars=[]"
  , checkCompileSummary "compiler_sanitize_az"
      (route "/item/{id}" # withRequirement "id" "\\A\\d+\\z")
      "OK prefix=/item regex={^/item/(?P<id>\\d+)$}sD vars=[id] hvars=[]"
  , checkCompileSummary "compiler_err_empty_req"
      (route "/item/{id}" # withRequirement "id" "^$")
      "ERR EmptyRequirement:id"
  , checkCompileSummary "compiler_err_digit_var"
      (route "/{0bar}")
      "ERR DigitVariableName:0bar:/{0bar}"
  , checkCompileSummary "compiler_err_dup_var"
      (route "/{name}/{name}")
      "ERR DuplicateVariable:name:/{name}/{name}"
  , checkCompileSummary "compiler_err_too_long_var"
      (route "/{abcdefghijklmnopqrstuvwxyz0123456}")
      "ERR VariableTooLong:abcdefghijklmnopqrstuvwxyz0123456:/{abcdefghijklmnopqrstuvwxyz0123456}"
  , checkCompileSummary "compiler_err_reserved_fragment"
      (route "/{_fragment}")
      "ERR ReservedParameter:_fragment:/{_fragment}"
  , checkCompileSummary "compiler_err_reserved_firewall"
      (route "/{_firewall}")
      "ERR ReservedParameter:_firewall:/{_firewall}"
  , checkCompileSummary "compiler_err_mapped_firewall"
      (route "/switch/{name:_firewall.id}")
      "ERR ReservedMappedParameter:name->_firewall:/switch/{name}"
  , checkCompileSummary "compiler_err_utf8_implicit_path"
      (route "/foé")
      "ERR Utf8Required:UTF-8 pattern without utf8 option: /foé"
  , checkCompileSummary "compiler_err_utf8_implicit_req"
      (route "/{bar}" # withRequirement "bar" "\\pM")
      "ERR Utf8Required:UTF-8 requirement without utf8 option for bar"
  ]

-- =========================================================================
-- 2. UrlMatcher Conformance Tests (75 tests)
-- =========================================================================

matcherTests :: Array TestOutcome
matcherTests =
  let
    ctxPost = makeContext "" "POST" "localhost" "http" 80 443 "/" []
    ctxHead = makeContext "" "HEAD" "localhost" "http" 80 443 "/" []
    ctxPut = makeContext "" "PUT" "localhost" "http" 80 443 "/" []
    ctxOpt = makeContext "" "OPTIONS" "localhost" "http" 80 443 "/" []
    ctxHost h = makeContext "" "GET" h "http" 80 443 "/" []
    ctxHttps = makeContext "" "GET" "localhost" "https" 80 443 "/" []

    colOnlyOpt3 = singleCol "bar" (route "/{foo}/{bar}/{baz}" # withDefaults [ Tuple "foo" (Just "foo"), Tuple "bar" (Just "bar"), Tuple "baz" (Just "baz") ])
    colSkipFirst = singleCol "bar" (route "/{foo}/{bar}" # withDefaults [ Tuple "foo" (Just "foo"), Tuple "bar" (Just "bar") ] # withRequirement "foo" "a|foo")
    colSkipDot = singleCol "bar" (route "/{foo}.{_format}" # withDefaults [ Tuple "foo" (Just "foo"), Tuple "_format" (Just "html") ] # withRequirement "foo" "a|foo")

    colAggMethods =
      emptyCollection
        # addRoute "foo1" (route "/foo" # withMethods [ "post" ])
        # addRoute "foo2" (route "/foo" # withMethods [ "put", "delete" ])

    colAdj =
      singleCol "test"
        (route "/{w}{x}{y}{z}.{_format}"
          # withDefaults [ Tuple "z" (Just "default-z"), Tuple "_format" (Just "html") ]
          # withRequirement "y" "y|Y")

    colCatchAll =
      emptyCollection
        # addRoute "a" (route "/")
        # addRoute "b" (route "/login")
        # addRoute "c" (route "/admin/")
        # addRoute "d" (route "/blog/{slug}/")
        # addRoute "e" (route "/{path}" # withRequirement "path" ".*")

    colVarLen =
      emptyCollection
        # addRoute "a" (route "/m/{v}b" # withRequirement "v" "[ab-]{1,4}")
        # addRoute "b" (route "/m/{v}a" # withRequirement "v" "[ab-]{1,4}")
        # addRoute "c" (route "/m/{v}" # withRequirement "v" "[ab-]{1,4}")
        # addRoute "d" (route "/m/{v}/a" # withRequirement "v" "[ab-]+")

    colDotAll =
      singleCol "foo" (route "/{path}" # withRequirement "path" ".+")

    colTrailSlashVar =
      singleCol "a" (route "/{slug}/" # withRequirement "slug" ".+")

    colEmptyTrailVar =
      singleCol "a" (route "/docs/{path}/" # withRequirement "path" ".*")

    colPriority =
      emptyCollection
        # addRouteWithPriority "catch" (route "/item/{slug}") 0
        # addRouteWithPriority "special" (route "/item/special") 10
        # addRouteWithPriority "tie_first" (route "/tie/{a}" # withRequirement "a" "[a-z]+") 5
        # addRouteWithPriority "tie_second" (route "/tie/{b}" # withRequirement "b" "[a-z]+") 5

    colShadowStatic =
      emptyCollection
        # addRoute "dyn_first" (route "/shadow/{x}")
        # addRoute "static_second" (route "/shadow/literal")

    colLocalized =
      emptyCollection
        # addRoute "admin.en" (route "/{!_locale}/admin" # withDefaults [ Tuple "_locale" (Just "en"), Tuple "_canonical_route" (Just "admin") ] # withRequirement "_locale" "en")
        # addRoute "admin.fr" (route "/{!_locale}/administration" # withDefaults [ Tuple "_locale" (Just "fr"), Tuple "_canonical_route" (Just "admin") ] # withRequirement "_locale" "fr")

    colNested =
      let
        sub1 =
          emptyCollection
            # addRoute "a" (route "/a")
            # addRoute "b" (route "/b")
            # addCollectionPrefix "/p" [] []
        sub2 =
          emptyCollection
            # addRoute "buz" (route "/buz")
            # addCollectionPrefix "/prefix" [] []
      in
        emptyCollection
          # flip addCollection sub1
          # addRoute "baz" (route "/{baz}")
          # flip addCollection sub2

    colDynPrefix =
      emptyCollection
        # addRoute "foo" (route "/{foo}")
        # addCollectionPrefix "/b" [] []
        # addCollectionPrefix "/{_locale}" [] []

    colOverride =
      let
        c1 = singleCol "foo" (route "/foo")
        c2 = singleCol "foo" (route "/foo1")
      in
        addCollection c1 c2

    colHostOrder =
      emptyCollection
        # addRoute "a" (route "/{slug}" # withRequirement "slug" "\\d+" # withHost "app.{sub}.{domain}")
        # addRoute "b" (route "/admin/report/{id}" # withRequirement "domain" ".+" # withHost "{domain}")
        # addRoute "c" (route "/admin/{slug}/{id}" # withRequirement "domain" ".+" # withHost "{tld}.{domain}")

    colHostOverride =
      emptyCollection
        # addRoute "a" (route "/{tenant}/dashboard" # withHost "{tenant}.example.com")
        # addRoute "b" (route "/{tenant}/report/{id}" # withHost "{id}.{tenant}.example.org")

    colUnicodeByteVsUtf8 =
      emptyCollection
        # addRoute "a" (route "/{a}" # withRequirement "a" "." # withUtf8 false)
        # addRoute "b" (route "/{a}" # withRequirement "a" "." # withUtf8 true)

    colUtf8Prefix =
      emptyCollection
        # addRoute "a" (route "/é{foo}" # withUtf8 true)
        # addRoute "b" (route "/è{bar}" # withUtf8 true)

    colLookaround =
      emptyCollection
        # addRoute "a" (route "/admin/{section}/{id}" # withRequirements [ Tuple "section" "(?<s>[a-z]+)(?<!x)", Tuple "id" "(?'i'\\d+)" ])
        # addRoute "b" (route "/hello{_}" # withRequirement "_" "/(?!/)")
        # addRoute "c" (route "/hello")

    colMapping =
      emptyCollection
        # addRoute "a" (route "/conference/{slug:conference}")
        # addRoute "b" (route "/conf/{conferenceSlug:conference.slug}")
  in
    [ checkMatch "match_zero" (singleCol "index" (route "/")) defaultContext "0" false "404 0"
    , checkMatch "match_no_config" emptyCollection defaultContext "/" false "NO_CONFIG"
    , checkMatch "match_static_basic" (singleCol "foo" (route "/foo")) defaultContext "/foo" false "MATCH foo {}"
    , checkMatch "match_405_single" (singleCol "foo" (route "/foo" # withMethods [ "post" ])) defaultContext "/foo" false "405 [POST]"
    , checkMatch "match_405_root" (singleCol "foo" (route "/" # withMethods [ "GET" ])) ctxPost "/" false "405 [GET]"
    , checkMatch "match_head_on_get" (singleCol "foo" (route "/foo" # withMethods [ "get" ])) ctxHead "/foo" false "MATCH foo {}"
    , checkMatch "match_head_only_head" (singleCol "foo" (route "/foo" # withMethods [ "head" ])) ctxHead "/foo" false "MATCH foo {}"
    , checkMatch "match_head_only_get_405" (singleCol "foo" (route "/foo" # withMethods [ "head" ])) defaultContext "/foo" false "405 [HEAD]"
    , checkMatch "match_405_aggregated" colAggMethods defaultContext "/foo" false "405 [POST,PUT,DELETE]"
    , checkMatch "match_param_and_default" (singleCol "foo" (route "/foo/{bar}" # withDefault "def" "test")) defaultContext "/foo/baz" false "MATCH foo {def=test, bar=baz}"
    , checkMatch "match_only_opt_root" colOnlyOpt3 defaultContext "/" false "MATCH bar {foo=foo, bar=bar, baz=baz}"
    , checkMatch "match_only_opt_1" colOnlyOpt3 defaultContext "/a" false "MATCH bar {foo=a, bar=bar, baz=baz}"
    , checkMatch "match_only_opt_2" colOnlyOpt3 defaultContext "/a/b" false "MATCH bar {foo=a, bar=b, baz=baz}"
    , checkMatch "match_only_opt_3" colOnlyOpt3 defaultContext "/a/b/c" false "MATCH bar {foo=a, bar=b, baz=c}"
    , checkMatch "match_cannot_skip_first_slash" colSkipFirst defaultContext "//b" false "404 //b"
    , checkMatch "match_cannot_skip_first_dot" colSkipDot defaultContext "/.json" false "404 /.json"
    , checkMatch "match_dyn_prefix" colDynPrefix defaultContext "/fr/b/foo" false "MATCH foo {_locale=fr, foo=foo}"
    , checkMatch "match_special_route_name" (singleCol "$péß^a|" (route "/bar")) defaultContext "/bar" false "MATCH $péß^a| {}"
    , checkMatch "match_important_var_ok" (singleCol "index" (route "/index.{!_format}" # withDefault "_format" "xml")) defaultContext "/index.xml" false "MATCH index {_format=xml}"
    , checkMatch "match_important_var_short_404" (singleCol "index" (route "/index.{!_format}" # withDefault "_format" "xml")) defaultContext "/index" false "404 /index"
    , checkMatch "match_localized_en" colLocalized defaultContext "/en/admin" false "MATCH admin {_locale=en}"
    , checkMatch "match_localized_fr" colLocalized defaultContext "/fr/administration" false "MATCH admin {_locale=fr}"
    , checkMatch "match_localized_miss" colLocalized defaultContext "/zz/admin" false "404 /zz/admin"
    , checkMatch "match_trailing_encoded_nl" (singleCol "foo" (route "/foo")) defaultContext "/foo%0a" false "404 /foo%0a"
    , checkMatch "match_dot_matches_newline" (singleCol "foo" (route "/{foo}/bar" # withRequirement "foo" ".+")) defaultContext "/%0A/bar" false "MATCH foo {foo=\n}"
    , checkMatch "match_overridden_new" colOverride defaultContext "/foo1" false "MATCH foo {}"
    , checkMatch "match_overridden_old_404" colOverride defaultContext "/foo" false "404 /foo"
    , checkMatch "match_eager_dash" (singleCol "test" (route "/{foo}-{bar}-" # withRequirements [ Tuple "foo" ".+", Tuple "bar" ".+" ])) defaultContext "/text1-text2-text3-text4-" false "MATCH test {foo=text1-text2-text3, bar=text4}"
    , checkMatch "match_adjacent_all" colAdj defaultContext "/wwwwwxYZ.xml" false "MATCH test {z=Z, _format=xml, w=wwwww, x=x, y=Y}"
    , checkMatch "match_adjacent_no_fmt" colAdj defaultContext "/wwwwwxyZZZ" false "MATCH test {z=ZZZ, _format=html, w=wwwww, x=x, y=y}"
    , checkMatch "match_adjacent_opt" colAdj defaultContext "/wwwwwxy" false "MATCH test {z=default-z, _format=html, w=wwwww, x=x, y=y}"
    , checkMatch "match_adjacent_too_short" colAdj defaultContext "/wxy.html" false "404 /wxy.html"
    , checkMatch "match_no_sep_opt_def" (singleCol "test" (route "/get{what}" # withDefault "what" "All")) defaultContext "/get" false "MATCH test {what=All}"
    , checkMatch "match_no_sep_opt_val" (singleCol "test" (route "/get{what}" # withDefault "what" "All")) defaultContext "/getSites" false "MATCH test {what=Sites}"
    , checkMatch "match_no_sep_opt_404" (singleCol "test" (route "/get{what}" # withDefault "what" "All")) defaultContext "/ge" false "404 /ge"
    , checkMatch "match_no_sep_req" (singleCol "test" (route "/get{what}Suffix")) defaultContext "/getSitesSuffix" false "MATCH test {what=Sites}"
    , checkMatch "match_default_req_next_sep_ok" (singleCol "test" (route "/{page}.{_format}")) defaultContext "/index.mobile.html" false "MATCH test {page=index, _format=mobile.html}"
    , checkMatch "match_default_req_disallows_slash" (singleCol "test" (route "/{page}.{_format}")) defaultContext "/index.sl/ash" false "404 /index.sl/ash"
    , checkMatch "match_default_req_disallows_dot" (singleCol "test" (route "/{page}.{_format}" # withRequirement "_format" "html|xml")) defaultContext "/do.t.html" false "404 /do.t.html"
    , checkMatch "match_dot_seg_dotdot" colDotAll defaultContext "/foo/../bar" false "404 /foo/../bar"
    , checkMatch "match_dot_seg_dot" colDotAll defaultContext "/foo/./bar" false "404 /foo/./bar"
    , checkMatch "match_dot_seg_encoded" colDotAll defaultContext "/foo/%2E%2E/bar" false "404 /foo/%2E%2E/bar"
    , checkMatch "match_dot_seg_encoded_slash" colDotAll defaultContext "/foo%2F..%2Fbar" false "404 /foo%2F..%2Fbar"
    , checkMatch "match_dot_safe_wellknown" colDotAll defaultContext "/.well-known/foo" false "MATCH foo {path=.well-known/foo}"
    , checkMatch "match_dot_safe_triple" colDotAll defaultContext "/foo/..." false "MATCH foo {path=foo/...}"
    , checkMatch "match_dot_safe_double_enc" colDotAll defaultContext "/foo/%252E%252E/bar" false "MATCH foo {path=foo/%2E%2E/bar}"
    , checkMatch "match_missing_slash_404" (singleCol "foo" (route "/foo/")) defaultContext "/foo" false "404 /foo"
    , checkMatch "match_extra_slash_404" (singleCol "foo" (route "/foo")) defaultContext "/foo/" false "404 /foo/"
    , checkMatch "match_double_slash_catchall_root" colCatchAll defaultContext "//" false "MATCH e {path=/}"
    , checkMatch "match_double_slash_catchall_login" colCatchAll defaultContext "/login//" false "MATCH e {path=login//}"
    , checkMatch "match_double_slash_catchall_blog" colCatchAll defaultContext "/blog/foo//" false "MATCH e {path=blog/foo//}"
    , checkMatch "match_scheme_mismatch_404" (singleCol "foo" (route "/foo" # withSchemes [ "https" ])) defaultContext "/foo" false "404 /foo"
    , checkMatch "match_scheme_ok" (singleCol "foo" (route "/foo" # withSchemes [ "https" ])) ctxHttps "/foo" false "MATCH foo {}"
    , checkMatch "match_decode_once" (singleCol "foo" (route "/foo/{foo}")) defaultContext "/foo/bar%2523" false "MATCH foo {foo=bar%23}"
    , checkMatch "match_host_dynamic" (singleCol "foo" (route "/foo/{foo}" # withHost "{locale}.example.com")) (ctxHost "en.example.com") "/foo/bar" false "MATCH foo {foo=bar, locale=en}"
    , checkMatch "match_host_case_insensitive" (singleCol "foo" (route "/" # withRequirement "locale" "EN|FR|DE" # withHost "{locale}.example.com")) (ctxHost "en.example.com") "/" false "MATCH foo {locale=en}"
    , checkMatch "match_path_case_sensitive" (singleCol "foo" (route "/{locale}" # withRequirement "locale" "EN|FR|DE")) defaultContext "/en" false "404 /en"
    , checkMatch "match_nested_a" colNested defaultContext "/p/a" false "MATCH a {}"
    , checkMatch "match_nested_baz" colNested defaultContext "/p" false "MATCH baz {baz=p}"
    , checkMatch "match_nested_buz" colNested defaultContext "/prefix/buz" false "MATCH buz {}"
    , checkMatch "match_unicode_byte_vs_utf8" colUnicodeByteVsUtf8 defaultContext "/é" false "MATCH b {a=é}"
    , checkMatch "match_utf8_prefix" colUtf8Prefix defaultContext "/éo" false "MATCH a {foo=o}"
    , checkMatch "match_utf8_varname" (singleCol "foo" (route "/foo/{bär}/{bäz?foo}" # withUtf8 true)) defaultContext "/foo/baz" false "MATCH foo {bäz=foo, bär=baz}"
    , checkMatch "match_host_var_order" colHostOrder (ctxHost "app.example.com") "/admin/report/1" false "MATCH b {id=1, domain=app.example.com}"
    , checkMatch "match_varlen_b" colVarLen defaultContext "/m/aa" false "MATCH b {v=a}"
    , checkMatch "match_varlen_a" colVarLen defaultContext "/m/ab" false "MATCH a {v=a}"
    , checkMatch "match_varlen_c" colVarLen defaultContext "/m/aa-" false "MATCH c {v=aa-}"
    , checkMatch "match_host_overrides_path_var" colHostOverride (ctxHost "acme.example.com") "/other/dashboard" false "MATCH a {tenant=acme}"
    , checkMatch "match_host_overrides_two_vars" colHostOverride (ctxHost "1.acme.example.org") "/other/report/2" false "MATCH b {tenant=acme, id=1}"
    , checkMatch "match_route_var_protected" (singleCol "a" (route "/foo/{_route}/{bar}")) defaultContext "/foo/abc/baz" false "MATCH a {bar=baz}"
    , checkMatch "match_lookbehind_ok" colLookaround defaultContext "/admin/report/42" false "MATCH a {section=report, id=42}"
    , checkMatch "match_lookbehind_reject_x" colLookaround defaultContext "/admin/ax/42" false "404 /admin/ax/42"
    , checkMatch "match_lookahead_slash" colLookaround defaultContext "/hello/" false "MATCH b {_=/}"
    , checkMatch "match_greedy_trailing_dotplus" (singleCol "a" (route "/{a}" # withRequirement "a" ".+")) defaultContext "/foo/" false "MATCH a {a=foo/}"
    , checkMatch "match_trailing_req_def_a_404" (singleCol "a" (route "/fr-fr/{a}" # withDefault "a" "aaa" # withRequirement "a" ".+")) defaultContext "/fr-fr/" false "404 /fr-fr/"
    , checkMatch "match_trailing_req_def_b_empty" (singleCol "b" (route "/en-en/{b}" # withDefault "b" "bbb" # withRequirement "b" ".*")) defaultContext "/en-en/" false "MATCH b {b=}"
    , checkMatch "match_multi_slash_trailing_var_1" colTrailSlashVar defaultContext "/members/" false "MATCH a {slug=members}"
    , checkMatch "match_multi_slash_trailing_var_2" colTrailSlashVar defaultContext "/members//" false "MATCH a {slug=members//}"
    , checkMatch "match_multi_slash_empty_var_1" colEmptyTrailVar defaultContext "/docs/" false "MATCH a {path=}"
    , checkMatch "match_multi_slash_empty_var_2" colEmptyTrailVar defaultContext "/docs//" false "MATCH a {path=/}"
    , checkMatch "match_multi_slash_empty_var_3" colEmptyTrailVar defaultContext "/docs///" false "MATCH a {path=//}"
    , checkMatch "match_dav_options_trailing" (singleCol "a" (route "/dav/{foo}" # withRequirement "foo" ".*" # withMethods [ "GET", "OPTIONS" ])) ctxOpt "/dav/files/bar/" false "MATCH a {foo=files/bar/}"
    , checkMatch "match_priority_high_wins" colPriority defaultContext "/item/special" false "MATCH special {}"
    , checkMatch "match_priority_tie_stable" colPriority defaultContext "/tie/abc" false "MATCH tie_first {a=abc}"
    , checkMatch "match_static_shadowed_by_dyn" colShadowStatic defaultContext "/shadow/literal" false "MATCH dyn_first {x=literal}"
    , checkMatch "match_param_req_with_def_default" (singleCol "test" (route "/test/{foo}" # withDefault "foo" "foo-" # withRequirement "foo" "\\w+")) defaultContext "/test" false "MATCH test {foo=foo-}"
    , checkMatch "match_param_req_with_def_invalid" (singleCol "test" (route "/test/{foo}" # withDefault "foo" "foo-" # withRequirement "foo" "\\w+")) defaultContext "/test/foo-" false "404 /test/foo-"
    , checkMatch "match_collection_host_override" (setCollectionHost "{locale}.example.com" [] [] (addRoute "foo" (route "/foo/{bar}") emptyCollection)) (ctxHost "fr.example.com") "/foo/baz" false "MATCH foo {bar=baz, locale=fr}"
    , checkMatch "match_mapping_single" colMapping defaultContext "/conference/vienna-2024" false "MATCH a {slug=vienna-2024}"
    , checkBool "match_mapping_preserved"
        (case compileRouter colMapping of
          Right r -> case matchPath r defaultContext "/conf/vienna-2024" of
            Matched m -> m.mapping == [ Tuple "conferenceSlug" (MapProperty "conference" "slug") ]
            _ -> false
          Left _ -> false)
    , checkMatch "match_remove_route" (removeRoute "a" (addRoute "a" (route "/a") (addRoute "b" (route "/b") emptyCollection))) defaultContext "/a" false "404 /a"
    , checkMatch "match_slash_with_verb" (addRoute "a" (route "/{foo}" # withMethods [ "put", "delete" ]) (addRoute "b" (route "/bar/") emptyCollection)) defaultContext "/bar/" false "MATCH b {}"
    , checkMatch "match_slash_with_verb_put" (addRoute "a" (route "/{foo}" # withMethods [ "put", "delete" ]) (addRoute "b" (route "/bar/") emptyCollection)) ctxPut "/bar" false "MATCH a {foo=bar}"
    ]

-- =========================================================================
-- 3. RedirectableUrlMatcher Conformance Tests (22 tests)
-- =========================================================================

redirectTests :: Array TestOutcome
redirectTests =
  let
    ctxPost = makeContext "" "POST" "localhost" "http" 80 443 "/" []
    ctxHead = makeContext "" "HEAD" "localhost" "http" 80 443 "/" []

    colFallback1 =
      emptyCollection
        # addRoute "foo" (route "/foo/")
        # addRoute "bar" (route "/{name}")

    colFallback2 =
      emptyCollection
        # addRoute "foo" (route "/foo")
        # addRoute "bar" (route "/{name}/")

    colBothVariants =
      emptyCollection
        # addRoute "a" (route "/foo/" # withSchemes [ "https" ])
        # addRoute "b" (route "/foo")

    colBothDynVariants =
      emptyCollection
        # addRoute "a" (route "/foo/{bar}/" # withSchemes [ "https" ])
        # addRoute "b" (route "/foo/{bar}")

    colSlashVerb =
      emptyCollection
        # addRoute "a" (route "/api/customers/{customerId}/contactpersons" # withMethods [ "post" ])
        # addRoute "b" (route "/api/customers/{customerId}/contactpersons/" # withMethods [ "get" ])

    colDoubleSlash = singleCol "foo" (route "/{path}/edit/" # withRequirement "path" ".+")
    colDoubleSlashScheme = singleCol "foo" (route "/{path}/edit" # withRequirement "path" ".+" # withSchemes [ "https" ])
  in
    [ checkMatch "redir_missing_slash" (singleCol "foo" (route "/foo/")) defaultContext "/foo" true "REDIRECT /foo/ route=foo scheme=null scheme_redirect=false {}"
    , checkMatch "redir_extra_slash" (singleCol "foo" (route "/foo")) defaultContext "/foo/" true "REDIRECT /foo route=foo scheme=null scheme_redirect=false {}"
    , checkMatch "redir_post_no_redirect" (singleCol "foo" (route "/foo/")) ctxPost "/foo" true "404 /foo"
    , checkMatch "redir_scheme_first" (singleCol "foo" (route "/foo" # withSchemes [ "FTP", "HTTPS" ])) defaultContext "/foo" true "REDIRECT /foo route=foo scheme=ftp scheme_redirect=true {}"
    , checkMatch "redir_scheme_already_ok" (singleCol "foo" (route "/foo" # withSchemes [ "https", "http" ])) defaultContext "/foo" true "MATCH foo {}"
    , checkMatch "redir_scheme_with_params" (singleCol "foo" (route "/foo/{bar}" # withSchemes [ "https" ])) defaultContext "/foo/baz" true "REDIRECT /foo/baz route=foo scheme=https scheme_redirect=true {bar=baz}"
    , checkMatch "redir_scheme_root" (singleCol "foo" (route "/" # withSchemes [ "https" ])) defaultContext "/" true "REDIRECT / route=foo scheme=https scheme_redirect=true {}"
    , checkMatch "redir_slash_with_params" (singleCol "foo" (route "/foo/{bar}/")) defaultContext "/foo/baz" true "REDIRECT /foo/baz/ route=foo scheme=null scheme_redirect=false {bar=baz}"
    , checkMatch "redir_preserves_encoding" (singleCol "foo" (route "/foo:bar/")) defaultContext "/foo%3Abar" true "REDIRECT /foo%3Abar/ route=foo scheme=null scheme_redirect=false {}"
    , checkMatch "redir_leading_dbl_slash" colDoubleSlash defaultContext "//evil.example/edit" true "REDIRECT /%2Fevil.example/edit/ route=foo scheme=null scheme_redirect=false {path=/evil.example}"
    , checkMatch "redir_leading_backslash" colDoubleSlash defaultContext "/\\evil.example/edit" true "REDIRECT /%5Cevil.example/edit/ route=foo scheme=null scheme_redirect=false {path=\\evil.example}"
    , checkMatch "redir_leading_tab_slash" colDoubleSlash defaultContext "/\t/evil.example/edit" true "REDIRECT /\t%2Fevil.example/edit/ route=foo scheme=null scheme_redirect=false {path=\t/evil.example}"
    , checkMatch "redir_scheme_leading_dbl_slash" colDoubleSlashScheme defaultContext "//evil.example/edit" true "REDIRECT /%2Fevil.example/edit route=foo scheme=https scheme_redirect=true {path=/evil.example}"
    , checkMatch "redir_fallback_add_slash" colFallback1 defaultContext "/foo" true "REDIRECT /foo/ route=foo scheme=null scheme_redirect=false {}"
    , checkMatch "redir_fallback_strip_slash" colFallback2 defaultContext "/foo/" true "REDIRECT /foo route=foo scheme=null scheme_redirect=false {}"
    , checkMatch "redir_missing_slash_and_scheme" (singleCol "foo" (route "/foo/" # withSchemes [ "https" ])) defaultContext "/foo" true "REDIRECT /foo/ route=foo scheme=https scheme_redirect=true {}"
    , checkMatch "redir_head_only_extra_slash" (singleCol "foo" (route "/foo" # withMethods [ "HEAD" ])) ctxHead "/foo/" true "REDIRECT /foo route=foo scheme=null scheme_redirect=false {}"
    , checkMatch "redir_both_variants_no_slash" colBothVariants defaultContext "/foo" true "REDIRECT /foo/ route=a scheme=https scheme_redirect=true {}"
    , checkMatch "redir_both_variants_with_slash" colBothVariants defaultContext "/foo/" true "REDIRECT /foo/ route=a scheme=https scheme_redirect=true {}"
    , checkMatch "redir_both_dyn_variants" colBothDynVariants defaultContext "/foo/baz" true "REDIRECT /foo/baz/ route=a scheme=https scheme_redirect=true {bar=baz}"
    , checkMatch "redir_slash_verb_precedence" colSlashVerb defaultContext "/api/customers/123/contactpersons" true "REDIRECT /api/customers/123/contactpersons/ route=b scheme=null scheme_redirect=false {customerId=123}"
    , checkMatch "redir_nongreedy_digits" (singleCol "a" (route "/{a}" # withRequirement "a" "\\d+")) defaultContext "/123/" true "REDIRECT /123 route=a scheme=null scheme_redirect=false {a=123}"
    , checkMatch "redir_trailing_req_default" (singleCol "a" (route "/fr-fr/{a}" # withDefault "a" "aaa" # withRequirement "a" ".+")) defaultContext "/fr-fr/" true "REDIRECT /fr-fr route=a scheme=null scheme_redirect=false {a=aaa}"
    ]

-- =========================================================================
-- 4. UrlGenerator Conformance Tests (58 tests)
-- =========================================================================

generatorTests :: Array TestOutcome
generatorTests =
  let
    ctxApp = makeContext "/app.php" "GET" "localhost" "http" 80 443 "/" []
    ctxAppHttps = makeContext "/app.php" "GET" "localhost" "https" 80 443 "/" []
    ctxApp8080 = makeContext "/app.php" "GET" "localhost" "http" 8080 443 "/" []
    ctxAppHttps8443 = makeContext "/app.php" "GET" "localhost" "https" 80 8443 "/" []
    ctxNoBase = makeContext "" "GET" "localhost" "http" 80 443 "/" []
    ctxGlobalFoo = makeContext "/app.php" "GET" "localhost" "http" 80 443 "/" [ Tuple "foo" (Just "bar") ]
    ctxGlobalLocDe = makeContext "/app.php" "GET" "localhost" "http" 80 443 "/" [ Tuple "_locale" (Just "de") ]
    ctxGlobalLocFr = makeContext "/app.php" "GET" "localhost" "http" 80 443 "/" [ Tuple "_locale" (Just "fr") ]
    ctxHostFr = makeContext "/app.php" "GET" "fr.example.com" "http" 80 443 "/" []
    ctxEmptyHost = makeContext "/app.php" "GET" "" "https" 80 443 "/" []
    ctxEmptyScheme = makeContext "/app.php" "GET" "example.com" "" 80 443 "/" []
    ctxRel = makeContext "/app.php" "GET" "example.com" "http" 80 443 "/fabien/symfony-is-great/" []

    optAbsUrl = defaultGenerateOptions { referenceType = AbsoluteUrl }
    optNetPath = defaultGenerateOptions { referenceType = NetworkPath }
    optRelPath = defaultGenerateOptions { referenceType = RelativePath }
    optNonStrict = defaultGenerateOptions { strictMode = NonStrict }
    optUnchecked = defaultGenerateOptions { strictMode = Unchecked }

    colLoc =
      emptyCollection
        # addRoute "about.en" (route "/{_locale}/about" # withDefaults [ Tuple "_locale" (Just "en"), Tuple "_canonical_route" (Just "about") ] # withRequirement "_locale" "en" # withHost "{_locale}.example.com")
        # addRoute "about.fr" (route "/{_locale}/a-propos" # withDefaults [ Tuple "_locale" (Just "fr"), Tuple "_canonical_route" (Just "about") ] # withRequirement "_locale" "fr" # withHost "{_locale}.example.com")

    colRel =
      emptyCollection
        # addRoute "article" (route "/{author}/{article}/")
        # addRoute "comments" (route "/{author}/{article}/comments")
        # addRoute "host" (route "/{article}" # withHost "{author}.example.com")
        # addRoute "scheme" (route "/{author}/blog" # withSchemes [ "https" ])
        # addRoute "unrelated" (route "/about")

    colAliases =
      let
        c0 = singleCol "a" (route "/foo")
        c1 = case addAlias "b" "a" c0 of
          Right x -> x
          Left _ -> c0
        c2 = case addAlias "c" "b" c1 of
          Right x -> x
          Left _ -> c1
      in c2

    colCircular =
      let
        c0 = emptyCollection
        c1 = case addAlias "a" "b" c0 of
          Right x -> x
          Left _ -> c0
        c2 = case addAlias "b" "c" c1 of
          Right x -> x
          Left _ -> c1
        c3 = case addAlias "c" "a" c2 of
          Right x -> x
          Left _ -> c2
      in c3

    colNamePref =
      addCollectionNamePrefix "app_" (singleCol "home" (route "/home"))

    specialChars = "@:[]/()*'\" +,;-._~&$<>|{}%\\^`!?foo=bar#id"
    expectedSpecialUrl =
      "OK /app.php/@:%5B%5D/%28%29*%27%22%20+,;-._~%26%24%3C%3E|%7B%7D%25%5C%5E%60!%3Ffoo=bar%23id"
        <> "/@:%5B%5D/%28%29*%27%22%20+,;-._~%26%24%3C%3E|%7B%7D%25%5C%5E%60!%3Ffoo=bar%23id"
        <> "?query=@:%5B%5D/%28%29*%27%22%20%2B,;-._~%26%24%3C%3E%7C%7B%7D%25%5C%5E%60!?foo%3Dbar%23id"
  in
    [ checkGen "gen_abs_url_port80" (singleCol "test" (route "/testing")) ctxApp "test" [] optAbsUrl "OK http://localhost/app.php/testing"
    , checkGen "gen_abs_url_https_443" (singleCol "test" (route "/testing")) ctxAppHttps "test" [] optAbsUrl "OK https://localhost/app.php/testing"
    , checkGen "gen_abs_url_port8080" (singleCol "test" (route "/testing")) ctxApp8080 "test" [] optAbsUrl "OK http://localhost:8080/app.php/testing"
    , checkGen "gen_abs_url_https_8443" (singleCol "test" (route "/testing")) ctxAppHttps8443 "test" [] optAbsUrl "OK https://localhost:8443/app.php/testing"
    , checkGen "gen_abs_path" (singleCol "test" (route "/testing/{foo}")) ctxApp "test" [ Tuple "foo" (Just "bar") ] defaultGenerateOptions "OK /app.php/testing/bar"
    , checkGen "gen_null_optional_omitted" (singleCol "test" (route "/testing.{format}" # withNullDefault "format")) ctxApp "test" [] defaultGenerateOptions "OK /app.php/testing"
    , checkGen "gen_null_non_optional_err" (singleCol "test" (route "/testing/{foo}/bar" # withNullDefault "foo")) ctxApp "test" [] defaultGenerateOptions "ERR InvalidParameter:test:foo:[^/]++:"
    , checkGen "gen_zero_param" (singleCol "test" (route "/testing/{page}")) ctxApp "test" [ Tuple "page" (Just "0") ] defaultGenerateOptions "OK /app.php/testing/0"
    , checkGen "gen_middle_optional_included" (singleCol "test" (route "/{slug}/{page}" # withDefault "slug" "index" # withDefault "page" "0")) ctxApp "test" [ Tuple "page" (Just "1") ] defaultGenerateOptions "OK /app.php/index/1"
    , checkGen "gen_all_optional_omitted" (singleCol "test" (route "/{slug}/{page}" # withDefault "slug" "index" # withDefault "page" "0")) ctxApp "test" [] defaultGenerateOptions "OK /app.php/"
    , checkGen "gen_global_param" (singleCol "test" (route "/testing/{foo}")) ctxGlobalFoo "test" [] defaultGenerateOptions "OK /app.php/testing/bar"
    , checkGen "gen_global_overrides_default" (singleCol "test" (route "/{_locale}" # withDefault "_locale" "en")) ctxGlobalLocDe "test" [] defaultGenerateOptions "OK /app.php/de"
    , checkGen "gen_localized_context" colLoc ctxGlobalLocFr "about" [] (optAbsUrl { defaultLocale = Just "en" }) "OK http://fr.example.com/app.php/fr/a-propos"
    , checkGen "gen_localized_region_fallback" colLoc ctxApp "about" [ Tuple "_locale" (Just "fr_FR") ] (optAbsUrl { defaultLocale = Just "en" }) "OK http://fr.example.com/app.php/fr/a-propos"
    , checkGen "gen_localized_explicit_route" colLoc ctxApp "about.fr" [ Tuple "_locale" (Just "en") ] (optAbsUrl { defaultLocale = Just "en" }) "OK http://fr.example.com/app.php/fr/a-propos"
    , checkGen "gen_route_not_found" (singleCol "foo" (route "/foo")) ctxApp "missing" [] defaultGenerateOptions "ERR RouteNotFound:missing"
    , checkGen "gen_missing_mandatory" (singleCol "test" (route "/testing/{foo}/{bar}")) ctxApp "test" [ Tuple "foo" (Just "1") ] defaultGenerateOptions "ERR MissingMandatoryParameters:test:bar"
    , checkGen "gen_invalid_alt_substring" (singleCol "test" (route "/{_locale}/blog" # withRequirement "_locale" "en|fr|vi|de")) ctxApp "test" [ Tuple "_locale" (Just "/evil.com") ] defaultGenerateOptions "ERR InvalidParameter:test:_locale:en|fr|vi|de:/evil.com"
    , checkGen "gen_invalid_nonstrict" (singleCol "test" (route "/testing/{foo}" # withDefault "foo" "1" # withRequirement "foo" "\\d+")) ctxApp "test" [ Tuple "foo" (Just "bar") ] optNonStrict "OK "
    , checkGen "gen_invalid_unchecked" (singleCol "test" (route "/testing/{foo}" # withDefault "foo" "1" # withRequirement "foo" "\\d+")) ctxApp "test" [ Tuple "foo" (Just "bar") ] optUnchecked "OK /app.php/testing/bar"
    , checkGen "gen_case_sensitive_err" (singleCol "test" (route "/{_locale}/testing" # withRequirement "_locale" "en|fr")) ctxApp "test" [ Tuple "_locale" (Just "EN") ] defaultGenerateOptions "ERR InvalidParameter:test:_locale:en|fr:EN"
    , checkGen "gen_trailing_nl_err" (singleCol "test" (route "/{_locale}/testing" # withRequirement "_locale" "en|fr")) ctxApp "test" [ Tuple "_locale" (Just "en\n") ] defaultGenerateOptions "ERR InvalidParameter:test:_locale:en|fr:en\n"
    , checkGen "gen_dot_allows_nl" (singleCol "test" (route "/testing/{foo}" # withRequirement "foo" ".+")) ctxApp "test" [ Tuple "foo" (Just "a\nb") ] defaultGenerateOptions "OK /app.php/testing/a%0Ab"
    , checkGen "gen_utf8_prop_reject" (singleCol "test" (route "/testing/{foo}" # withRequirement "foo" "\\pL+" # withUtf8 true)) ctxApp "test" [ Tuple "foo" (Just "abc123") ] defaultGenerateOptions "ERR InvalidParameter:test:foo:\\pL+:abc123"
    , checkGen "gen_utf8_prop_ok" (singleCol "test" (route "/testing/{foo}" # withRequirement "foo" "\\pL+" # withUtf8 true)) ctxApp "test" [ Tuple "foo" (Just "café") ] defaultGenerateOptions "OK /app.php/testing/caf%C3%A9"
    , checkGen "gen_scheme_forces_abs" (singleCol "test" (route "/" # withSchemes [ "Ftp", "https" ])) ctxApp "test" [] defaultGenerateOptions "OK ftp://localhost/app.php/"
    , checkGen "gen_leading_double_slash_safe" (singleCol "test" (route "/{slug}" # withRequirement "slug" ".+")) ctxNoBase "test" [ Tuple "slug" (Just "/evil.example") ] defaultGenerateOptions "OK /%2Fevil.example"
    , checkGen "gen_leading_double_slash_abs" (singleCol "test" (route "/{slug}" # withRequirement "slug" ".+")) ctxNoBase "test" [ Tuple "slug" (Just "/evil.example") ] optAbsUrl "OK http://localhost//evil.example"
    , checkGen "gen_query_same_as_default_omitted" (singleCol "test" (route "/test" # withDefault "page" "1")) ctxApp "test" [ Tuple "page" (Just "1") ] defaultGenerateOptions "OK /app.php/test"
    , checkGen "gen_query_diff_from_default" (singleCol "test" (route "/test" # withDefault "page" "1")) ctxApp "test" [ Tuple "page" (Just "2") ] defaultGenerateOptions "OK /app.php/test?page=2"
    , checkGen "gen_full_rfc3986_encoding" (singleCol "test" (route ("/" <> specialChars <> "/{varpath}") # withRequirement "varpath" ".+")) ctxApp "test" [ Tuple "varpath" (Just specialChars), Tuple "query" (Just specialChars) ] defaultGenerateOptions expectedSpecialUrl
    , checkGen "gen_static_dot_segments_encoded" (singleCol "test" (route "/dir/../dir/..")) ctxApp "test" [] defaultGenerateOptions "OK /app.php/dir/%2E%2E/dir/%2E%2E"
    , checkGen "gen_param_dot_segment_rejected" (singleCol "test" (route "/foo/{path}/bar" # withRequirement "path" ".+")) ctxApp "test" [ Tuple "path" (Just "../admin") ] defaultGenerateOptions "ERR InvalidParameter:test:path:dot-segment:../admin"
    , checkGen "gen_param_encoded_slash_dot_rejected" (singleCol "test" (route "/foo/{path}" # withRequirement "path" ".+")) ctxApp "test" [ Tuple "path" (Just "..%2Fadmin") ] defaultGenerateOptions "ERR InvalidParameter:test:path:dot-segment:..%2Fadmin"
    , checkGen "gen_param_safe_dots" (singleCol "test" (route "/foo/{path}.json" # withRequirement "path" ".+")) ctxApp "test" [ Tuple "path" (Just ".../a../..a/.a/a.") ] defaultGenerateOptions "OK /app.php/foo/.../a../..a/.a/a..json"
    , checkGen "gen_encoded_slash_preserved" (singleCol "test" (route "/dir/{path}/dir2" # withRequirement "path" "[a-z/]+")) ctxApp "test" [ Tuple "path" (Just "foo/bar%2Fbaz") ] defaultGenerateOptions "OK /app.php/dir/foo/bar%2Fbaz/dir2"
    , checkGen "gen_encoded_slash_disallowed_default" (singleCol "test" (route "/{page}.{_format}")) ctxApp "test" [ Tuple "page" (Just "index"), Tuple "_format" (Just "sl%2Fash") ] defaultGenerateOptions "ERR InvalidParameter:test:_format:[^/]++:sl%2Fash"
    , checkGen "gen_query_slash_and_pct2f" (singleCol "test" (route "/get")) ctxApp "test" [ Tuple "a" (Just "foo/bar"), Tuple "b" (Just "foo%2Fbar") ] defaultGenerateOptions "OK /app.php/get?a=foo/bar&b=foo%2Fbar"
    , checkGen "gen_important_always_included" (singleCol "test" (route "/{page}.{!_format}" # withDefault "_format" "mobile.html")) ctxApp "test" [ Tuple "page" (Just "index") ] defaultGenerateOptions "OK /app.php/index.mobile.html"
    , checkGen "gen_host_different_network_path" (singleCol "test" (route "/{name}" # withHost "{locale}.example.com")) ctxApp "test" [ Tuple "name" (Just "Fabien"), Tuple "locale" (Just "fr") ] defaultGenerateOptions "OK //fr.example.com/app.php/Fabien"
    , checkGen "gen_host_same_abs_path" (singleCol "test" (route "/{name}" # withHost "{locale}.example.com")) ctxHostFr "test" [ Tuple "name" (Just "Fabien"), Tuple "locale" (Just "fr") ] defaultGenerateOptions "OK /app.php/Fabien"
    , checkGen "gen_host_case_insensitive" (singleCol "test" (route "/" # withRequirement "locale" "en|de|fr" # withHost "{locale}.FooBar.com")) ctxApp "test" [ Tuple "locale" (Just "EN") ] optNetPath "OK //EN.FooBar.com/app.php/"
    , checkGen "gen_host_forbidden_hash" (singleCol "test" (route "/dashboard" # withHost "{tenant}.example.com")) ctxApp "test" [ Tuple "tenant" (Just "evil#") ] optAbsUrl "ERR InvalidParameter:test:tenant:forbidden-host-char:evil#"
    , checkGen "gen_host_forbidden_idna_dot" (singleCol "test" (route "/dashboard" # withHost "{tenant}.example.com")) ctxApp "test" [ Tuple "tenant" (Just ("evil\x3002" <> "com")) ] optAbsUrl ("ERR InvalidParameter:test:tenant:forbidden-host-char:evil\x3002" <> "com")
    , checkGen "gen_host_ipv6_valid" (singleCol "test" (route "/dashboard" # withRequirement "domain" ".+" # withHost "{domain}")) ctxApp "test" [ Tuple "domain" (Just "[::1]") ] optAbsUrl "OK http://[::1]/app.php/dashboard"
    , checkGen "gen_host_ipv6_invalid" (singleCol "test" (route "/dashboard" # withRequirement "domain" ".+" # withHost "{domain}")) ctxApp "test" [ Tuple "domain" (Just "[::1]:80") ] optAbsUrl "ERR InvalidParameter:test:domain:forbidden-host-char:[::1]:80"
    , checkGen "gen_host_empty_fallback_path" (singleCol "test" (route "/route")) ctxEmptyHost "test" [] optAbsUrl "OK /app.php/route"
    , checkGen "gen_scheme_empty_fallback_net" (singleCol "test" (route "/path")) ctxEmptyScheme "test" [] optAbsUrl "OK //example.com/app.php/path"
    , checkGen "gen_rel_comments" colRel ctxRel "comments" [ Tuple "author" (Just "fabien"), Tuple "article" (Just "symfony-is-great"), Tuple "page" (Just "2") ] optRelPath "OK comments?page=2"
    , checkGen "gen_rel_sibling" colRel ctxRel "article" [ Tuple "author" (Just "fabien"), Tuple "article" (Just "twig-is-great") ] optRelPath "OK ../twig-is-great/"
    , checkGen "gen_rel_cross_host" colRel ctxRel "host" [ Tuple "author" (Just "bernhard"), Tuple "article" (Just "forms-are-great") ] optRelPath "OK //bernhard.example.com/app.php/forms-are-great"
    , checkGen "gen_alias_chain" colAliases ctxApp "c" [] defaultGenerateOptions "OK /app.php/foo"
    , checkGen "gen_circular_alias" colCircular ctxApp "a" [] defaultGenerateOptions "ERR CircularAlias:a:a -> b -> c -> a"
    , checkGen "gen_fragment_encoded" (singleCol "test" (route "/testing")) ctxApp "test" [ Tuple "_fragment" (Just "frag ment?/") ] defaultGenerateOptions "OK /app.php/testing#frag%20ment?/"
    , checkGen "gen_fragment_default" (singleCol "test" (route "/testing" # withDefault "_fragment" "sec")) ctxApp "test" [] defaultGenerateOptions "OK /app.php/testing#sec"
    , checkGen "gen_lookaround_stripped" (singleCol "test" (route "/{foo}/bar/{baz}" # withRequirements [ Tuple "foo" ".+(?!$)", Tuple "baz" ".+?" ])) ctxApp "test" [ Tuple "foo" (Just "a/b"), Tuple "baz" (Just "c/d/e") ] defaultGenerateOptions "OK /app.php/a/b/bar/c/d/e"
    , checkGen "gen_query_defaults_and_override"
        (singleCol "user" (route "/user/{id}" # withDefaultQuery [ Tuple "page" (QScalar "1"), Tuple "sort" (QScalar "name") ]))
        ctxApp "user" [ Tuple "id" (Just "123") ]
        (defaultGenerateOptions { queryParams = [ Tuple "page" (QScalar "2"), Tuple "sort" QNull, Tuple "tags" (QList [ QScalar "a", QScalar "b" ]), Tuple "id" (QScalar "456") ] })
        "OK /app.php/user/123?page=2&tags%5B0%5D=a&tags%5B1%5D=b&id=456"
    , checkGen "gen_name_prefix" colNamePref ctxApp "app_home" [] defaultGenerateOptions "OK /app.php/home"
    ]

-- =========================================================================
-- 5. getRelativePath Conformance Tests (14 tests)
-- =========================================================================

relativePathTests :: Array TestOutcome
relativePathTests =
  [ checkStr "relpath_same_dir" "" (getRelativePath "/same/dir/" "/same/dir/")
  , checkStr "relpath_root_to_file" "file" (getRelativePath "/" "/file")
  , checkStr "relpath_extra_to_dir" "./" (getRelativePath "/same/dir/extra-file" "/same/dir/")
  , checkStr "relpath_parent" "../" (getRelativePath "/parent/dir/" "/parent/")
  , checkStr "relpath_deep_up" "../../x/y/z/" (getRelativePath "/a/b/" "/x/y/z/")
  , checkStr "relpath_empty_sub" ".//" (getRelativePath "/a/b/c/" "/a/b/c//")
  , checkStr "relpath_colon_first_seg" "./file:with-colon" (getRelativePath "/dir/" "/dir/file:with-colon")
  , checkStr "relpath_colon_nested" "subdir/file:with-colon" (getRelativePath "/dir/" "/dir/subdir/file:with-colon")
  , checkStr "relpath_colon_dir" "./:subdir/" (getRelativePath "/dir/" "/dir/:subdir/")
  , checkStr "relpath_backslash" "./\\\\example.com" (getRelativePath "/dir/file" "/dir/\\\\example.com")
  , checkStr "relpath_space" "./ //example.com" (getRelativePath "/dir/file" "/dir/ //example.com")
  , checkStr "relpath_tab" "./\t//example.com" (getRelativePath "/dir/file" "/dir/\t//example.com")
  , checkStr "relpath_unicode" "../<µ>/e=mc²" (getRelativePath "/special-chars/sp%20ce/1€/mäh/e=mc²" "/special-chars/sp%20ce/1€/<µ>/e=mc²")
  , checkStr "relpath_not_rooted" "dir/file" (getRelativePath "not-rooted" "dir/file")
  ]

-- =========================================================================
-- 6. Large 500-Route Table Tests (39 tests)
-- =========================================================================

large500Tests :: Array TestOutcome
large500Tests =
  case buildLargeSuite of
    Left err -> [ { name: "500_compile", passed: false, detail: err } ]
    Right suite ->
      let
        st = routerStats suite.router
        expectedMatches =
          [ "MATCH home {_controller=Home::index}"
          , "MATCH static_resources_benchmarks {_section=resources, _page=benchmarks}"
          , "MATCH contact_submit {_controller=Contact::submit}"
          , "405 [GET,POST]"
          , "MATCH health {_controller=Health::check}"
          , "MATCH metrics {_controller=Metrics::export}"
          , "REDIRECT /metrics route=metrics scheme=https scheme_redirect=true {_controller=Metrics::export}"
          , "REDIRECT /pricing/ route=pricing scheme=null scheme_redirect=false {_controller=Page::pricing}"
          , "MATCH api_v1_users_list {page=1}"
          , "MATCH api_v1_users_list {page=7}"
          , "MATCH api_v1_orders_show {id=4201}"
          , "MATCH api_v1_orders_delete {id=4201}"
          , "405 [GET,PUT,PATCH,DELETE]"
          , "MATCH api_v2_audits_sub {_format=csv, id=99, itemId=evt-42}"
          , "MATCH api_v2_audits_sub {_format=json, id=99, itemId=evt-42}"
          , "MATCH admin_billing_edit {id=123, tenant=acme}"
          , "REDIRECT /admin/billing/ route=admin_billing_index scheme=https scheme_redirect=true {tenant=acme}"
          , "REDIRECT /admin/billing/ route=admin_billing_index scheme=https scheme_redirect=true {tenant=acme}"
          , "MATCH blog_show {_format=rss, _locale=fr, slug=bonjour-le-monde}"
          , "MATCH docs_archive {page=1, _locale=ja, year=2026, month=12}"
          , "MATCH shop_books_cat {subcat=poésie, category=littérature}"
          , "MATCH shop_electronics_product {sku=EL123456, slug=écouteurs-pro}"
          , "MATCH media_cover_orig {name=sunset-2026}"
          , "MATCH media_cover_thumb {name=sunset-2026}"
          , "MATCH media_cover_base {name=sunset-2026}"
          , "MATCH uuid_deployment_get {uuid=550e8400-e29b-41d4-a716-446655440000}"
          , "MATCH uuid_pipeline_action {uuid=550e8400-e29b-41d4-a716-446655440000, action=restart}"
          , "MATCH legacy_vip {id=77}"
          , "MATCH legacy_static_override {_controller=Legacy::status}"
          , "MATCH legacy_generic {path=old/path/here}"
          , "MATCH semver_pkg {name=symfony-routing, major=8, minor=2, patch=2}"
          , "MATCH coords {lat=48.8566, lon=-2.3522}"
          , "MATCH fallback_catchall {_controller=Fallback::show, slug=unknown/deep/page}"
          ]
        expectedGens =
          [ "OK /developers/benchmarks"
          , "OK /api/v2/audits/99/items/evt-42.csv"
          , "OK https://acme.admin.example.com/admin/billing/123/edit"
          , "OK /shop/books/litt%C3%A9rature/po%C3%A9sie"
          , "OK /pkg/symfony-routing/v8.2.2?ref=tag/v8.2.2"
          ]
        matchChecks = Array.zipWith
          (\q exp ->
            let
              res = if q.redirectable then matchPathRedirectable suite.router q.ctx q.path else matchPath suite.router q.ctx q.path
            in
              checkStr q.label exp (showMatchResult res)
          )
          suite.queries
          expectedMatches
        genChecks = Array.zipWith
          (\g exp ->
            let
              actual = case generateUrl suite.router g.ctx g.name g.params of
                Right u -> "OK " <> u
                Left e -> "ERR " <> showGenerateError e
            in
              checkStr g.label exp actual
          )
          suite.genQueries
          expectedGens
      in
        [ checkStr "500_total_routes" "500" (show st.totalRoutes) ]
          <> matchChecks
          <> genChecks

-- =========================================================================
-- 7. Reverse Generation -> Match Round-Trip Tests (8 tests)
-- =========================================================================

roundTripTests :: Array TestOutcome
roundTripTests =
  case buildLargeSuite of
    Left err -> [ { name: "rt_compile", passed: false, detail: err } ]
    Right suite ->
      let
        rtCheck label ctx rName params expectedRoute =
          case generateUrl suite.router ctx rName params of
            Left e -> { name: label, passed: false, detail: "GEN_ERR " <> showGenerateError e }
            Right url ->
              let
                pathOnly = case CU.indexOf (Pattern "?") url of
                  Nothing -> url
                  Just qIdx -> CU.slice 0 qIdx url
              in
                case matchPath suite.router ctx pathOnly of
                  Matched m ->
                    if m.routeName == expectedRoute then
                      { name: label, passed: true, detail: url <> " -> " <> showMatchResult (Matched m) }
                    else
                      { name: label, passed: false, detail: "WRONG ROUTE: " <> m.routeName <> " url=" <> url }
                  other ->
                    { name: label, passed: false, detail: "MATCH_FAIL url=" <> url <> " res=" <> showMatchResult other }
        adminCtx = makeContext "" "GET" "acme.admin.example.com" "https" 80 443 "/" []
      in
        [ rtCheck "rt_static" defaultContext "static_security_overview" [] "static_security_overview"
        , rtCheck "rt_api_show" defaultContext "api_v1_products_show" [ Tuple "id" (Just "888") ] "api_v1_products_show"
        , rtCheck "rt_api_nested" defaultContext "api_v2_reports_sub" [ Tuple "id" (Just "12"), Tuple "itemId" (Just "q4-summary"), Tuple "_format" (Just "xml") ] "api_v2_reports_sub"
        , rtCheck "rt_blog_optional" defaultContext "blog_archive" [ Tuple "_locale" (Just "de"), Tuple "year" (Just "2026"), Tuple "month" (Just "05") ] "blog_archive"
        , rtCheck "rt_shop_unicode" defaultContext "shop_books_cat" [ Tuple "category" (Just "français"), Tuple "subcat" (Just "théâtre") ] "shop_books_cat"
        , rtCheck "rt_media_orig" defaultContext "media_poster_orig" [ Tuple "name" (Just "keynote-2026") ] "media_poster_orig"
        , rtCheck "rt_admin_host" adminCtx "admin_analytics_edit" [ Tuple "tenant" (Just "acme"), Tuple "id" (Just "7") ] "admin_analytics_edit"
        , rtCheck "rt_coords" defaultContext "coords" [ Tuple "lat" (Just "-33.8688"), Tuple "lon" (Just "151.2093") ] "coords"
        ]

-- =========================================================================
-- 8. Adversarial Hardening, Mutation-Killing & Stack-Safety Regression Suite
-- =========================================================================

repeatUnit :: String -> Int -> String
repeatUnit s n = go n ""
  where
  go k acc
    | k <= 0 = acc
    | otherwise = go (k - 1) (acc <> s)

buildManyEntries :: Int -> RouteCollection
buildManyEntries count = { entries: go 0 [], aliases: [] }
  where
  go i acc
    | i >= count = acc
    | otherwise =
        let
          r =
            if mod i 2 == 0 then route ("/bulk/s/" <> show i)
            else route ("/bulk/d/" <> show i <> "/{id}")
        in
          go (i + 1) (Array.snoc acc { name: "b" <> show i, route: r, priority: 0 })

hardeningRegressionTests :: Array TestOutcome
hardeningRegressionTests =
  let
    ctxApp = makeContext "/app.php" "GET" "localhost" "http" 80 443 "/" []
    ctxHost h = makeContext "" "GET" h "http" 80 443 "/" []
    ctxEmptyLoc = makeContext "/app.php" "GET" "localhost" "http" 80 443 "/" [ Tuple "_locale" (Just "") ]
    ctxDel = makeContext "" "DELETE" "localhost" "http" 80 443 "/" []
    optAbsUrl = defaultGenerateOptions { referenceType = AbsoluteUrl }
    optNonStrict = defaultGenerateOptions { strictMode = NonStrict }
    optUnchecked = defaultGenerateOptions { strictMode = Unchecked }

    -- 1. Astral-plane (non-BMP) Unicode radix prefixes sharing UTF-16 high surrogate (M1)
    colAstral =
      emptyCollection
        # addRoute "rocket" (route "/\x1F680/{id}" # withUtf8 true)
        # addRoute "grin" (route "/\x1F600/{id}" # withUtf8 true)
        # addRoute "car" (route "/\x1F697/{id}" # withUtf8 true)
        # addRoute "a_rocket" (route "/a\x1F680/{id}" # withUtf8 true)
        # addRoute "a_grin" (route "/a\x1F600/{id}" # withUtf8 true)

    -- 2. Localized route with {_locale} in host pattern
    locHostRoute =
      route "/{_locale}/about"
        # withHost "{_locale}.example.com"
        # withDefaults [ Tuple "_locale" (Just "en"), Tuple "_canonical_route" (Just "about") ]
        # withRequirement "_locale" "en"
    colLocHost = singleCol "about.en" locHostRoute

    -- 3. RedirectController open-redirect validation
    redirCtrlFb = "Symfony\\Bundle\\FrameworkBundle\\Controller\\RedirectController"
    redirCtrlRt = "Symfony\\Component\\Routing\\Controller\\RedirectController"

    -- 4. Dynamic shadowing static via urlSlash (M2) and shadowed root after POST catchall
    colShadowUrlSlash =
      emptyCollection
        # addRoute "dyn" (route "/hello{_}" # withRequirement "_" "/(?!/)")
        # addRoute "stat" (route "/hello")

    colShadowTrailingStatic =
      emptyCollection
        # addRoute "dyn" (route "/{x}")
        # addRoute "stat" (route "/foo/")

    colShadowRootPost =
      emptyCollection
        # addRoute "catch" (route "/{p}" # withRequirement "p" ".*" # withMethods [ "POST" ])
        # addRoute "root" (route "/")

    -- 5. removeRoute alias cleanup (M8)
    colRemoveAlias =
      let
        c0 = singleCol "a" (route "/a")
        c1 = case addAlias "al" "a" c0 of
          Right x -> x
          Left _ -> c0
        c2 = removeRoute "a" c1
      in
        addRoute "a" (route "/new") c2

    -- 6. Circular localized alias & empty _locale fallback & null default vs ""
    colCircLoc =
      let
        c0 = singleCol "about" (route "/about")
        c1 = case addAlias "about.fr" "about.de" c0 of
          Right x -> x
          Left _ -> c0
        c2 = case addAlias "about.de" "about.fr" c1 of
          Right x -> x
          Left _ -> c1
      in c2

    colLocFr =
      singleCol "about.fr"
        (route "/{_locale}/a-propos"
          # withDefaults [ Tuple "_locale" (Just "fr"), Tuple "_canonical_route" (Just "about") ]
          # withRequirement "_locale" "fr")

    -- 7. Large 500-route fallback_catchall negative lookahead exclusions
    largeExclTests = case buildLargeSuite of
      Left err -> [ { name: "500_excl_compile", passed: false, detail: err } ]
      Right suite ->
        [ checkStr "500_catchall_excl_api" "404 /api/v9/nonexistent" (showMatchResult (matchPath suite.router defaultContext "/api/v9/nonexistent"))
        , checkStr "500_catchall_excl_admin" "404 /admin/nonexistent" (showMatchResult (matchPath suite.router defaultContext "/admin/nonexistent"))
        , checkStr "500_catchall_excl_metrics" "404 /metrics" (showMatchResult (matchPath suite.router defaultContext "/metrics"))
        , checkStr "500_catchall_excl_contact" "405 [GET,POST]" (showMatchResult (matchPath suite.router ctxDel "/contact"))
        ]

    -- 8. Stack-safety & ReDoS regression checks (above Python 1,000 recursion limit)
    stressDecStr = repeatUnit "a%20é" 600 -- 3,000 chars
    stressEncStr = repeatUnit "é " 1500 -- 3,000 chars
    stressUtf8Str = repeatUnit "é\x1F680" 1000 -- 3,000 code units
    stressBulkRes = case compileRouter (buildManyEntries 1500) of
      Left err -> "ERR " <> showCompileError err
      Right r -> show r.totalRoutes <> ":" <> showMatchResult (matchPath r defaultContext "/bulk/d/1499/42")
    stressMatchPath = "/" <> repeatUnit "ab" 1250 -- 2,501 chars
    stressMatchCol = singleCol "g" (route "/{x}" # withRequirement "x" "(?:a|b)+")
    stressMatchOk = case compileRouter stressMatchCol of
      Right r -> case matchPath r defaultContext stressMatchPath of
        Matched m -> case Array.index m.params 0 of
          Just (Tuple "x" (Just v)) -> CU.length v == 2500
          _ -> false
        _ -> false
      Left _ -> false
    redosCol = singleCol "redos" (route "/{x}" # withRequirement "x" "(a+)+b")
    redosPath = "/" <> repeatUnit "a" 25 <> "c"

    -- Host compile summary helper (checks hostRegex too!)
    checkHostRegex name r expected =
      let
        actual = case compileRoute r of
          Left e -> "ERR " <> showCompileError e
          Right cr -> case cr.hostRegex of
            Nothing -> "NONE"
            Just hr -> "OK hregex=" <> hr <> " regex=" <> cr.regex
      in
        checkStr name expected actual
  in
    [ -- Astral-plane Unicode radix tree (M1)
      checkMatch "match_astral_rocket" colAstral defaultContext "/\x1F680/1" false "MATCH rocket {id=1}"
    , checkMatch "match_astral_grin" colAstral defaultContext "/\x1F600/2" false "MATCH grin {id=2}"
    , checkMatch "match_astral_car" colAstral defaultContext "/\x1F697/3" false "MATCH car {id=3}"
    , checkMatch "match_astral_split_rocket" colAstral defaultContext "/a\x1F680/4" false "MATCH a_rocket {id=4}"
    , checkMatch "match_astral_split_grin" colAstral defaultContext "/a\x1F600/5" false "MATCH a_grin {id=5}"

    -- Localized host _locale requirement preservation
    , checkHostRegex "compiler_localized_host_keeps_locale_req"
        locHostRoute
        "OK hregex={^(?P<_locale>en)\\.example\\.com$}sDi regex={^/en/about$}sD"
    , checkMatch "match_localized_host_mismatch" colLocHost (ctxHost "fr.example.com") "/en/about" false "404 /en/about"
    , checkMatch "match_localized_host_ok" colLocHost (ctxHost "en.example.com") "/en/about" false "MATCH about {_locale=en}"

    -- Host reserved attributes (M9)
    , checkCompileSummary "compiler_err_host_reserved_controller"
        (route "/ok" # withHost "{_controller}.example.com")
        "ERR ReservedParameter:_controller:{_controller}.example.com"
    , checkCompileSummary "compiler_err_host_reserved_firewall"
        (route "/ok" # withHost "{_firewall}.example.com")
        "ERR ReservedParameter:_firewall:{_firewall}.example.com"
    , checkCompileSummary "compiler_err_host_reserved_firewall_ctx"
        (route "/ok" # withHost "{_firewall_context}.example.com")
        "ERR ReservedParameter:_firewall_context:{_firewall_context}.example.com"
    , checkCompileSummary "compiler_err_host_mapped_reserved"
        (route "/ok" # withHost "{sub:_firewall.id}.example.com")
        "ERR ReservedMappedParameter:sub->_firewall:{sub}.example.com"

    -- RedirectController open-redirect validation
    , checkCompileSummary "compiler_err_redirect_ctrl_path"
        (route "/{path}" # withDefaults [ Tuple "_controller" (Just redirCtrlFb), Tuple "path" (Just "/target") ])
        "ERR RedirectTargetOverride:path:/{path}"
    , checkCompileSummary "compiler_err_redirect_ctrl_invoke_route"
        (route "/{route}" # withDefaults [ Tuple "_controller" (Just ("\\" <> redirCtrlFb <> "::__invoke")), Tuple "route" (Just "home") ])
        "ERR RedirectTargetOverride:route:/{route}"
    , checkCompileSummary "compiler_err_redirect_ctrl_url_action_path"
        (route "/{path}" # withDefaults [ Tuple "_controller" (Just (redirCtrlFb <> "::urlRedirectAction")), Tuple "path" (Just "/t") ])
        "ERR RedirectTargetOverride:path:/{path}"
    , checkCompileSummary "compiler_err_redirect_ctrl_host_route"
        (route "/ok" # withHost "{route}.example.com" # withDefaults [ Tuple "_controller" (Just (redirCtrlRt <> "::redirectAction")), Tuple "route" (Just "home") ])
        "ERR RedirectTargetOverride:route:{route}.example.com"
    , checkCompileSummary "compiler_redirect_ctrl_both_allows_path"
        (route "/{path}" # withDefaults [ Tuple "_controller" (Just (redirCtrlRt <> "::__invoke")), Tuple "route" (Just "home"), Tuple "path" (Just "/t") ])
        "OK prefix= regex={^/(?P<path>[^/]++)?$}sD vars=[path] hvars=[]"
    , checkCompileSummary "compiler_redirect_ctrl_no_target_ok"
        (route "/{path}" # withDefault "_controller" redirCtrlRt)
        "OK prefix= regex={^/(?P<path>[^/]++)$}sD vars=[path] hvars=[]"

    -- Invalid regex compilation errors
    , checkBool "compiler_err_invalid_leading_quant"
        (case compileRoute (route "/{x}" # withRequirement "x" "+abc") of
          Left _ -> true
          Right _ -> false)
    , checkBool "compiler_err_invalid_reversed_braces"
        (case compileRoute (route "/{x}" # withRequirement "x" "a{2,1}") of
          Left _ -> true
          Right _ -> false)
    , checkBool "compiler_err_invalid_backref"
        (case compileRoute (route "/{x}" # withRequirement "x" "(a)\\1") of
          Left _ -> true
          Right _ -> false)

    -- Invalid UTF-8 bytes, NUL byte, lowercase hex dot-segments
    , checkMatch "match_invalid_utf8_ff_u8true" (singleCol "a" (route "/{a}" # withRequirement "a" ".+" # withUtf8 true)) defaultContext "/%FF" false "404 /%FF"
    , checkMatch "match_invalid_utf8_c3_u8true" (singleCol "a" (route "/{a}" # withRequirement "a" ".+" # withUtf8 true)) defaultContext "/%C3" false "404 /%C3"
    , checkMatch "match_invalid_utf8_ff_u8false" (singleCol "a" (route "/{a}" # withRequirement "a" "." # withUtf8 false)) defaultContext "/%FF" false "MATCH a {a=ÿ}"
    , checkMatch "match_invalid_utf8_c3a9_u8false_dot" (singleCol "a" (route "/{a}" # withRequirement "a" "." # withUtf8 false)) defaultContext "/%C3%A9" false "404 /%C3%A9"
    , checkMatch "match_invalid_utf8_c3a9_u8false_dot2" (singleCol "a" (route "/{a}" # withRequirement "a" ".." # withUtf8 false)) defaultContext "/%C3%A9" false "MATCH a {a=é}"
    , checkMatch "match_invalid_utf8_static_u8true_ff" (singleCol "a" (route "/ÿ" # withUtf8 true)) defaultContext "/%FF" false "404 /%FF"
    , checkMatch "match_valid_utf8_static_u8true_c3bf" (singleCol "a" (route "/ÿ" # withUtf8 true)) defaultContext "/%C3%BF" false "MATCH a {}"
    , checkMatch "match_nul_byte_u8false" (singleCol "a" (route "/{a}" # withRequirement "a" "." # withUtf8 false)) defaultContext "/%00" false "MATCH a {a=\x00}"
    , checkMatch "match_nul_byte_u8true" (singleCol "a" (route "/{a}" # withRequirement "a" "." # withUtf8 true)) defaultContext "/%00" false "MATCH a {a=\x00}"
    , checkMatch "match_lowercase_pct_dot_seg" (singleCol "a" (route "/{a}" # withRequirement "a" ".+")) defaultContext "/foo/%2e%2e/bar" false "404 /foo/%2e%2e/bar"
    , checkMatch "match_lowercase_pct_slash_dot_seg" (singleCol "a" (route "/{a}" # withRequirement "a" ".+")) defaultContext "/foo%2f..%2fbar" false "404 /foo%2f..%2fbar"

    -- Zero-length regex repetitions
    , checkMatch "match_zerolen_plus_empty" (singleCol "a" (route "/{x}" # withRequirement "x" "(?:a?)+")) defaultContext "/" false "MATCH a {x=}"
    , checkMatch "match_zerolen_brace_empty" (singleCol "a" (route "/{x}" # withRequirement "x" "(?:a?){1,3}")) defaultContext "/" false "MATCH a {x=}"
    , checkMatch "match_zerolen_alt_empty" (singleCol "a" (route "/{x}" # withRequirement "x" "(?:|foo)+")) defaultContext "/" false "MATCH a {x=}"
    , checkMatch "match_zerolen_alt_foo" (singleCol "a" (route "/{x}" # withRequirement "x" "(?:|foo)+")) defaultContext "/foo" false "MATCH a {x=foo}"

    -- Inline case flags & case-insensitive char class ranges
    , checkMatch "match_inline_ci_en" (singleCol "a" (route "/{x}" # withRequirement "x" "(?i)en|fr")) defaultContext "/EN" false "MATCH a {x=EN}"
    , checkMatch "match_inline_ci_fr" (singleCol "a" (route "/{x}" # withRequirement "x" "(?i)en|fr")) defaultContext "/FR" false "MATCH a {x=FR}"
    , checkMatch "match_inline_ci_toggle_ok" (singleCol "a" (route "/{x}" # withRequirement "x" "a(?i)b(?-i)c")) defaultContext "/aBc" false "MATCH a {x=aBc}"
    , checkMatch "match_inline_ci_toggle_reject" (singleCol "a" (route "/{x}" # withRequirement "x" "a(?i)b(?-i)c")) defaultContext "/aBC" false "404 /aBC"
    , checkMatch "match_host_inline_cs_reject" (singleCol "a" (route "/" # withHost "{sub}.example.com" # withRequirement "sub" "(?-i)ABC")) (ctxHost "abc.example.com") "/" false "NO_CONFIG"
    , checkMatch "match_host_inline_cs_ok" (singleCol "a" (route "/" # withHost "{sub}.example.com" # withRequirement "sub" "(?-i)abc")) (ctxHost "abc.example.com") "/" false "MATCH a {sub=abc}"
    , checkMatch "match_ci_range_underscore_reject" (singleCol "a" (route "/{x}" # withRequirement "x" "(?i:[@-C])")) defaultContext "/_" false "404 /_"
    , checkMatch "match_ci_range_lower_ok" (singleCol "a" (route "/{x}" # withRequirement "x" "(?i:[@-C])")) defaultContext "/a" false "MATCH a {x=a}"

    -- POSIX char classes & full PCRE2 Unicode property tables
    , checkMatch "match_posix_digit_ok" (singleCol "a" (route "/{x}" # withRequirement "x" "[[:digit:]]+")) defaultContext "/123" false "MATCH a {x=123}"
    , checkMatch "match_posix_digit_reject" (singleCol "a" (route "/{x}" # withRequirement "x" "[[:digit:]]+")) defaultContext "/d]" false "404 /d]"
    , checkMatch "match_posix_neg_digit" (singleCol "a" (route "/{x}" # withRequirement "x" "[[:^digit:]]+")) defaultContext "/abc" false "MATCH a {x=abc}"
    , checkMatch "match_unicode_lu_polish" (singleCol "a" (route "/{x}" # withRequirement "x" "\\p{Lu}+" # withUtf8 true)) defaultContext "/\x0141" false "MATCH a {x=\x0141}"
    , checkMatch "match_unicode_ll_polish" (singleCol "a" (route "/{x}" # withRequirement "x" "\\p{Ll}+" # withUtf8 true)) defaultContext "/\x0142" false "MATCH a {x=\x0142}"
    , checkMatch "match_unicode_l_vietnamese" (singleCol "a" (route "/{x}" # withRequirement "x" "\\p{L}+" # withUtf8 true)) defaultContext "/\x1EBF" false "MATCH a {x=\x1EBF}"
    , checkMatch "match_unicode_l_reject_greek_qmark" (singleCol "a" (route "/{x}" # withRequirement "x" "\\p{L}+" # withUtf8 true)) defaultContext "/\x037E" false "404 /\x037E"

    -- Word boundaries (M6) and positive lookahead/lookbehind (M11, M12)
    , checkMatch "match_word_boundary_ok" (singleCol "a" (route "/{x}" # withRequirement "x" ".*\\bfoo\\b.*")) defaultContext "/bar foo baz" false "MATCH a {x=bar foo baz}"
    , checkMatch "match_word_boundary_reject" (singleCol "a" (route "/{x}" # withRequirement "x" ".*\\bfoo\\b.*")) defaultContext "/foobar" false "404 /foobar"
    , checkMatch "match_not_word_boundary_ok" (singleCol "a" (route "/{x}" # withRequirement "x" ".*\\Bfoo\\B.*")) defaultContext "/afoob" false "MATCH a {x=afoob}"
    , checkMatch "match_pos_lookahead_ok" (singleCol "a" (route "/{x}" # withRequirement "x" "(?=[a-z]+\\d)[a-z0-9]+")) defaultContext "/abc1" false "MATCH a {x=abc1}"
    , checkMatch "match_pos_lookahead_reject" (singleCol "a" (route "/{x}" # withRequirement "x" "(?=[a-z]+\\d)[a-z0-9]+")) defaultContext "/abcd" false "404 /abcd"
    , checkMatch "match_pos_lookbehind_ok" (singleCol "a" (route "/{x}" # withRequirement "x" "[a-z0-9]+(?<=\\d)")) defaultContext "/abc1" false "MATCH a {x=abc1}"
    , checkMatch "match_pos_lookbehind_reject" (singleCol "a" (route "/{x}" # withRequirement "x" "[a-z0-9]+(?<=\\d)")) defaultContext "/abcd" false "404 /abcd"

    -- Important trailing var {!a}
    , checkMatch "match_important_trailing_var_404" (singleCol "a" (route "/{!a}" # withRequirement "a" ".+")) defaultContext "/foo/" false "404 /foo/"
    , checkMatch "redir_important_trailing_var" (singleCol "a" (route "/{!a}" # withRequirement "a" ".+")) defaultContext "/foo/" true "REDIRECT /foo route=a scheme=null scheme_redirect=false {a=foo}"
    , checkMatch "match_important_trailing_var_slash" (singleCol "a" (route "/{!a}/" # withRequirement "a" ".+")) defaultContext "/foo//" false "MATCH a {a=foo//}"

    -- Dynamic shadowing static via urlSlash (M2) & shadowed root after POST catchall & static double-slash (M3)
    , checkMatch "redir_shadowed_static_urlslash" colShadowUrlSlash defaultContext "/hello/" true "MATCH dyn {_=/}"
    , checkMatch "match_shadowed_static_trailing_slash" colShadowTrailingStatic defaultContext "/foo" false "MATCH dyn {x=foo}"
    , checkMatch "match_shadowed_root_after_post_root" colShadowRootPost defaultContext "/" false "MATCH root {}"
    , checkMatch "match_shadowed_root_after_post_dblslash" colShadowRootPost defaultContext "//" false "405 [POST]"
    , checkMatch "match_static_trailing_slash_dblslash_404" (singleCol "a" (route "/foo/")) defaultContext "/foo//" false "404 /foo//"
    , checkMatch "redir_static_trailing_slash_dblslash_404" (singleCol "a" (route "/foo/")) defaultContext "/foo//" true "404 /foo"
    , checkMatch "redir_static_no_slash_dblslash" (singleCol "a" (route "/foo")) defaultContext "/foo//" true "REDIRECT /foo route=a scheme=null scheme_redirect=false {}"

    -- removeRoute alias cleanup (M8)
    , checkGen "gen_remove_route_cleans_alias" colRemoveAlias ctxApp "al" [] defaultGenerateOptions "ERR RouteNotFound:al"

    -- Generator fixes & M4, M5, M7
    , checkGen "gen_circular_localized_alias" colCircLoc ctxApp "about" [ Tuple "_locale" (Just "fr") ] (defaultGenerateOptions { defaultLocale = Just "en" }) "ERR CircularAlias:about.fr:about.fr -> about.de -> about.fr"
    , checkGen "gen_empty_locale_param_fallback" colLocFr ctxApp "about" [ Tuple "_locale" (Just "") ] (defaultGenerateOptions { defaultLocale = Just "fr" }) "OK /app.php/fr/a-propos"
    , checkGen "gen_empty_locale_ctx_fallback" colLocFr ctxEmptyLoc "about" [] (defaultGenerateOptions { defaultLocale = Just "fr" }) "OK /app.php/fr/a-propos"
    , checkGen "gen_null_default_empty_path_param" (singleCol "p" (route "/foo/{bar}" # withNullDefault "bar" # withRequirement "bar" ".*")) ctxApp "p" [ Tuple "bar" (Just "") ] defaultGenerateOptions "OK /app.php/foo"
    , checkGen "gen_null_default_empty_query_param" (singleCol "q" (route "/x" # withNullDefault "a")) ctxApp "q" [ Tuple "a" (Just "") ] defaultGenerateOptions "OK /app.php/x"
    , checkGen "gen_empty_default_null_query_param" (singleCol "q" (route "/x" # withDefault "a" "")) ctxApp "q" [ Tuple "a" Nothing ] defaultGenerateOptions "OK /app.php/x"
    , checkGen "gen_null_default_zero_query_param" (singleCol "q" (route "/x" # withNullDefault "a")) ctxApp "q" [ Tuple "a" (Just "0") ] defaultGenerateOptions "OK /app.php/x?a=0"
    , checkGen "gen_double_encoded_pct252f" (singleCol "t" (route "/dir/{path}" # withRequirement "path" ".+")) ctxApp "t" [ Tuple "path" (Just "a%252Fb") ] defaultGenerateOptions "OK /app.php/dir/a%25252Fb"
    , checkGen "gen_cross_boundary_dot_allowed" (singleCol "t" (route "/foo/{a}.txt" # withRequirement "a" ".+")) ctxApp "t" [ Tuple "a" (Just ".") ] defaultGenerateOptions "OK /app.php/foo/..txt"
    , checkGen "gen_cross_boundary_dot_rejected" (singleCol "t" (route "/foo/{a}." # withRequirement "a" ".+")) ctxApp "t" [ Tuple "a" (Just ".") ] defaultGenerateOptions "ERR InvalidParameter:t:a:dot-segment:."
    , checkGen "gen_host_nonstrict_bad_req" (singleCol "h" (route "/p" # withHost "{sub}.example.com" # withRequirement "sub" "[a-z]+")) ctxApp "h" [ Tuple "sub" (Just "123") ] (optNonStrict { referenceType = AbsoluteUrl }) "OK "
    , checkGen "gen_host_unchecked_bad_req" (singleCol "h" (route "/p" # withHost "{sub}.example.com" # withRequirement "sub" "[a-z]+")) ctxApp "h" [ Tuple "sub" (Just "123") ] (optUnchecked { referenceType = AbsoluteUrl }) "OK http://123.example.com/app.php/p"
    , checkGen "gen_host_nonstrict_forbidden" (singleCol "h" (route "/p" # withHost "{sub}.example.com" # withRequirement "sub" ".+")) ctxApp "h" [ Tuple "sub" (Just "a#b") ] (optNonStrict { referenceType = AbsoluteUrl }) "OK "
    , checkGen "gen_host_unchecked_forbidden" (singleCol "h" (route "/p" # withHost "{sub}.example.com" # withRequirement "sub" ".+")) ctxApp "h" [ Tuple "sub" (Just "a#b") ] (optUnchecked { referenceType = AbsoluteUrl }) "OK "
    , checkGen "gen_path_nonstrict_dot" (singleCol "p" (route "/foo/{x}" # withRequirement "x" ".+")) ctxApp "p" [ Tuple "x" (Just "../a") ] optNonStrict "OK "
    , checkGen "gen_path_unchecked_dot" (singleCol "p" (route "/foo/{x}" # withRequirement "x" ".+")) ctxApp "p" [ Tuple "x" (Just "../a") ] optUnchecked "OK "
    , checkGen "gen_host_ipv6_mapped_v4" (singleCol "t" (route "/dashboard" # withRequirement "domain" ".+" # withHost "{domain}")) ctxApp "t" [ Tuple "domain" (Just "[::ffff:192.0.2.128]") ] optAbsUrl "OK http://[::ffff:192.0.2.128]/app.php/dashboard"
    , checkGen "gen_host_ipv6_7groups_dd" (singleCol "t" (route "/dashboard" # withRequirement "domain" ".+" # withHost "{domain}")) ctxApp "t" [ Tuple "domain" (Just "[1:2:3:4:5:6:7::]") ] optAbsUrl "OK http://[1:2:3:4:5:6:7::]/app.php/dashboard"
    , checkGen "gen_host_ipv6_8groups_dd_err" (singleCol "t" (route "/dashboard" # withRequirement "domain" ".+" # withHost "{domain}")) ctxApp "t" [ Tuple "domain" (Just "[1:2:3:4:5:6:7:8::]") ] optAbsUrl "ERR InvalidParameter:t:domain:forbidden-host-char:[1:2:3:4:5:6:7:8::]"
    , checkGen "gen_host_ipv6_mapped_bad_octet_err" (singleCol "t" (route "/dashboard" # withRequirement "domain" ".+" # withHost "{domain}")) ctxApp "t" [ Tuple "domain" (Just "[::ffff:256.0.0.1]") ] optAbsUrl "ERR InvalidParameter:t:domain:forbidden-host-char:[::ffff:256.0.0.1]"

    -- Stack-safety & ReDoS regression checks
    , checkStr "stress_rawurldecode_3000" "1800" (show (CU.length (rawUrlDecode stressDecStr)))
    , checkStr "stress_encodepath_3000" "13500" (show (CU.length (encodePath stressEncStr)))
    , checkStr "stress_utf8bytes_3000" "6000" (show (Array.length (stringToUtf8Bytes stressUtf8Str)))
    , checkStr "stress_compile_1500_routes" "1500:MATCH b1499 {id=42}" stressBulkRes
    , checkBool "stress_match_2500_chars" stressMatchOk
    , checkMatch "stress_redos_nested_plus" redosCol defaultContext redosPath false ("404 " <> redosPath)
    ] <> largeExclTests
