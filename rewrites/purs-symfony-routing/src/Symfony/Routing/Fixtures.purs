module Symfony.Routing.Fixtures
  ( LargeSuite
  , build500RouteCollection
  , buildLargeSuite
  , runBenchWorkload
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Int.Bits ((.&.))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Symfony.Routing (CompiledRouter, MatchResult(..), RequestContext, RouteCollection, addRoute, addRouteWithPriority, compileRouter, defaultContext, generateUrl, makeContext, matchPath, matchPathRedirectable, route, showCompileError, withDefault, withDefaults, withHost, withMethods, withRequirement, withRequirements, withSchemes, withUtf8)

type LargeSuite =
  { router :: CompiledRouter
  , queries :: Array { label :: String, ctx :: RequestContext, path :: String, redirectable :: Boolean }
  , genQueries :: Array { label :: String, ctx :: RequestContext, name :: String, params :: Array (Tuple String (Maybe String)) }
  }

-- | Builds a realistic 500-route application routing table spanning:
-- | - 150 static routes (pages, auth, docs, legal, localized, trailing-slash, host/scheme/method restricted)
-- | - 350 dynamic routes across 12 domain prefix trees, REST verbs, Unicode slugs, ambiguous prefixes,
-- |   multi-tenant hosts, priority overrides, and a catch-all fallback.
build500RouteCollection :: RouteCollection
build500RouteCollection =
  let
    c0 = { entries: [], aliases: [] }
    -- 1. Core & static routes (150 static routes)
    c1 = addStaticPages c0
    -- 2. REST API v1 & v2 resources (120 dynamic routes with multi-method 405 cases)
    c2 = addApiResources c1
    -- 3. Multi-tenant admin routes with host patterns & HTTPS schemes (60 dynamic routes)
    c3 = addAdminRoutes c2
    -- 4. Blog / News / Docs with optional trailing params & formats (60 dynamic routes)
    c4 = addContentRoutes c3
    -- 5. E-commerce & Unicode UTF-8 slug routes (50 dynamic routes)
    c5 = addShopRoutes c4
    -- 6. Ambiguous prefix / media / file / priority override routes (59 dynamic routes)
    c6 = addAmbiguousAndPriorityRoutes c5
    -- 7. Catch-all fallback at negative priority (1 route -> total 500!)
    c7 = addRouteWithPriority
      "fallback_catchall"
      (route "/{slug}" # withRequirement "slug" "(?!api/|admin/|metrics$|contact$).+" # withMethods [ "GET" ] # withDefault "_controller" "Fallback::show")
      (-100)
      c6
  in
    c7

addStaticPages :: RouteCollection -> RouteCollection
addStaticPages col =
  let
    base =
      [ Tuple "home" (route "/" # withDefault "_controller" "Home::index")
      , Tuple "about" (route "/about" # withDefault "_controller" "Page::about")
      , Tuple "contact" (route "/contact" # withMethods [ "GET" ] # withDefault "_controller" "Contact::form")
      , Tuple "contact_submit" (route "/contact" # withMethods [ "POST" ] # withDefault "_controller" "Contact::submit")
      , Tuple "pricing" (route "/pricing/" # withDefault "_controller" "Page::pricing")
      , Tuple "health" (route "/healthz" # withMethods [ "GET" ] # withDefault "_controller" "Health::check")
      , Tuple "ready" (route "/readyz" # withMethods [ "GET" ] # withDefault "_controller" "Health::ready")
      , Tuple "metrics" (route "/metrics" # withSchemes [ "https" ] # withDefault "_controller" "Metrics::export")
      , Tuple "login_form" (route "/auth/login" # withMethods [ "GET" ] # withSchemes [ "https" ])
      , Tuple "login_post" (route "/auth/login" # withMethods [ "POST" ] # withSchemes [ "https" ])
      ]
    c1 = foldl (\c (Tuple n r) -> addRoute n r c) col base
    -- Add 140 structured static routes across 14 sections x 10 pages
    sections =
      [ "company", "legal", "support", "features", "solutions", "partners", "careers"
      , "security", "compliance", "developers", "status", "community", "events", "resources"
      ]
    pages =
      [ "overview", "faq", "guide", "terms", "privacy", "changelog", "roadmap", "benchmarks", "press", "team" ]
  in
    foldl
      (\c sec ->
        foldl
          (\c' pg ->
            let
              rName = "static_" <> sec <> "_" <> pg
              rPath = "/" <> sec <> "/" <> pg
            in
              addRoute rName (route rPath # withDefault "_section" sec # withDefault "_page" pg) c'
          )
          c
          pages
      )
      c1
      sections

addApiResources :: RouteCollection -> RouteCollection
addApiResources col =
  let
    -- 20 resources x 6 routes each = 120 routes
    resources =
      [ "users", "orders", "products", "invoices", "payments", "customers", "projects", "tasks"
      , "comments", "reviews", "notifications", "webhooks", "tokens", "sessions", "teams"
      , "roles", "permissions", "reports", "exports", "audits"
      ]
    addOne c res =
      let
        v = if res == "users" || res == "orders" || res == "products" || res == "invoices" || res == "payments" || res == "customers" || res == "projects" || res == "tasks" || res == "comments" || res == "reviews" then "v1" else "v2"
        p = "/api/" <> v <> "/" <> res
      in
        c
          # addRoute ("api_" <> v <> "_" <> res <> "_list")
              (route (p <> "/list/{page}") # withDefault "page" "1" # withRequirement "page" "\\d+" # withMethods [ "GET" ])
          # addRoute ("api_" <> v <> "_" <> res <> "_create")
              (route p # withMethods [ "POST" ] # withDefault "_action" "create")
          # addRoute ("api_" <> v <> "_" <> res <> "_show")
              (route (p <> "/{id}") # withRequirement "id" "\\d+" # withMethods [ "GET" ])
          # addRoute ("api_" <> v <> "_" <> res <> "_update")
              (route (p <> "/{id}") # withRequirement "id" "\\d+" # withMethods [ "PUT", "PATCH" ])
          # addRoute ("api_" <> v <> "_" <> res <> "_delete")
              (route (p <> "/{id}") # withRequirement "id" "\\d+" # withMethods [ "DELETE" ])
          # addRoute ("api_" <> v <> "_" <> res <> "_sub")
              (route (p <> "/{id}/items/{itemId}.{_format}")
                # withDefaults [ Tuple "_format" (Just "json") ]
                # withRequirements [ Tuple "id" "\\d+", Tuple "itemId" "[a-zA-Z0-9-]+", Tuple "_format" "json|xml|csv" ]
                # withMethods [ "GET" ])
  in
    foldl addOne col resources

addAdminRoutes :: RouteCollection -> RouteCollection
addAdminRoutes col =
  let
    -- 15 modules x 4 routes = 60 routes
    mods =
      [ "dashboard", "users", "billing", "catalog", "inventory", "shipping", "discounts"
      , "analytics", "settings", "logs", "queues", "caches", "plugins", "themes", "backups"
      ]
    addOne c m =
      c
        # addRoute ("admin_" <> m <> "_index")
            (route ("/admin/" <> m <> "/") # withHost "{tenant}.admin.example.com" # withRequirement "tenant" "[a-z0-9-]+" # withSchemes [ "https" ] # withMethods [ "GET" ])
        # addRoute ("admin_" <> m <> "_edit")
            (route ("/admin/" <> m <> "/{id}/edit") # withHost "{tenant}.admin.example.com" # withRequirements [ Tuple "tenant" "[a-z0-9-]+", Tuple "id" "\\d+" ] # withSchemes [ "https" ] # withMethods [ "GET", "POST" ])
        # addRoute ("admin_" <> m <> "_export")
            (route ("/admin/" <> m <> "/export.{_format}") # withHost "{tenant}.admin.example.com" # withDefaults [ Tuple "_format" (Just "csv") ] # withRequirements [ Tuple "tenant" "[a-z0-9-]+", Tuple "_format" "csv|xlsx|json" ] # withSchemes [ "https" ])
        # addRoute ("admin_" <> m <> "_audit")
            (route ("/admin/" <> m <> "/{year}/{month}/{id}") # withRequirements [ Tuple "year" "\\d{4}", Tuple "month" "\\d{2}", Tuple "id" "\\d+" ] # withMethods [ "GET" ])
  in
    foldl addOne col mods

addContentRoutes :: RouteCollection -> RouteCollection
addContentRoutes col =
  let
    -- 10 channels x 6 routes = 60 routes
    channels =
      [ "blog", "news", "docs", "tutorials", "guides", "releases", "stories", "podcasts", "videos", "academy" ]
    addOne c ch =
      c
        # addRoute (ch <> "_archive")
            (route ("/{_locale}/" <> ch <> "/{year}/{month}/{page}")
              # withDefaults [ Tuple "page" (Just "1") ]
              # withRequirements [ Tuple "_locale" "en|fr|de|es|ja", Tuple "year" "\\d{4}", Tuple "month" "\\d{2}", Tuple "page" "\\d+" ])
        # addRoute (ch <> "_show")
            (route ("/{_locale}/" <> ch <> "/{slug}.{_format}")
              # withDefaults [ Tuple "_format" (Just "html") ]
              # withRequirements [ Tuple "_locale" "en|fr|de|es|ja", Tuple "slug" "[a-z0-9-]+", Tuple "_format" "html|json|rss" ])
        # addRoute (ch <> "_tag")
            (route ("/" <> ch <> "/tag/{tag}/{page}")
              # withDefaults [ Tuple "page" (Just "1") ]
              # withRequirements [ Tuple "tag" "[a-z0-9_-]+", Tuple "page" "\\d+" ])
        # addRoute (ch <> "_author")
            (route ("/" <> ch <> "/author/{username}")
              # withRequirement "username" "[a-zA-Z0-9_.-]+")
        # addRoute (ch <> "_feed")
            (route ("/" <> ch <> "/feed.{_format}")
              # withDefaults [ Tuple "_format" (Just "xml") ]
              # withRequirement "_format" "xml|atom|json")
        # addRoute (ch <> "_search")
            (route ("/" <> ch <> "/search/{query}")
              # withDefault "query" ""
              # withRequirement "query" "[^/]*"
              # withUtf8 true)
  in
    foldl addOne col channels

addShopRoutes :: RouteCollection -> RouteCollection
addShopRoutes col =
  let
    -- 10 verticals x 5 routes = 50 routes (with Unicode UTF-8 slugs!)
    verticals =
      [ "books", "music", "electronics", "clothing", "home", "sports", "toys", "beauty", "grocery", "garden" ]
    addOne c v =
      c
        # addRoute ("shop_" <> v <> "_product")
            (route ("/shop/" <> v <> "/p/{sku}-{slug}")
              # withRequirements [ Tuple "sku" "[A-Z]{2,4}\\d{4,8}", Tuple "slug" "[\\p{L}0-9-]+" ]
              # withUtf8 true)
        # addRoute ("shop_" <> v <> "_review")
            (route ("/shop/" <> v <> "/p/{sku}/reviews/{page}")
              # withDefault "page" "1"
              # withRequirements [ Tuple "sku" "[A-Z]{2,4}\\d{4,8}", Tuple "page" "\\d+" ])
        # addRoute ("shop_" <> v <> "_brand")
            (route ("/shop/" <> v <> "/brand/{brand}")
              # withRequirement "brand" "[\\p{L}0-9_ -]+"
              # withUtf8 true)
        # addRoute ("shop_" <> v <> "_promo")
            (route ("/shop/" <> v <> "/promo/{code}")
              # withRequirement "code" "[A-Z0-9]{4,12}")
        # addRoute ("shop_" <> v <> "_cat")
            (route ("/shop/" <> v <> "/{category}/{subcat}")
              # withDefaults [ Tuple "subcat" (Just "all") ]
              # withRequirements [ Tuple "category" "[\\p{L}0-9-]+", Tuple "subcat" "[\\p{L}0-9-]+" ]
              # withUtf8 true)
  in
    foldl addOne col verticals

addAmbiguousAndPriorityRoutes :: RouteCollection -> RouteCollection
addAmbiguousAndPriorityRoutes col =
  let
    -- Ambiguous media routes (10)
    mediaNames = [ "img", "vid", "doc", "avatar", "banner", "icon", "cover", "poster", "slide", "chart" ]
    c1 = foldl
      (\c m ->
        c
          # addRoute ("media_" <> m <> "_orig")
              (route ("/media/" <> m <> "/{name}-original.jpg") # withRequirement "name" "[a-z0-9-]+")
          # addRoute ("media_" <> m <> "_thumb")
              (route ("/media/" <> m <> "/{name}-thumb.jpg") # withRequirement "name" "[a-z0-9-]+")
          # addRoute ("media_" <> m <> "_base")
              (route ("/media/" <> m <> "/{name}.jpg") # withRequirement "name" "[a-z0-9-]+")
      )
      col
      mediaNames
    -- UUID & regex routes (20)
    entities =
      [ "account", "workspace", "pipeline", "cluster", "deployment", "secret", "artifact", "job", "runner", "environment" ]
    uuidRe = "[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}"
    c2 = foldl
      (\c e ->
        c
          # addRoute ("uuid_" <> e <> "_get")
              (route ("/x/" <> e <> "/{uuid}") # withRequirement "uuid" uuidRe # withMethods [ "GET" ])
          # addRoute ("uuid_" <> e <> "_action")
              (route ("/x/" <> e <> "/{uuid}/{action}") # withRequirements [ Tuple "uuid" uuidRe, Tuple "action" "start|stop|restart|status" ] # withMethods [ "POST" ])
      )
      c1
      entities
    -- Priority override & file routes (9) -> 30 + 20 + 9 = 59 routes!
    c3 = c2
      # addRouteWithPriority "legacy_generic" (route "/legacy/{path}" # withRequirement "path" ".+") 0
      # addRouteWithPriority "legacy_vip" (route "/legacy/vip/{id}" # withRequirement "id" "\\d+") 10
      # addRouteWithPriority "legacy_static_override" (route "/legacy/status" # withDefault "_controller" "Legacy::status") 20
      # addRoute "files_download" (route "/files/{path}" # withRequirement "path" ".+")
      # addRoute "short_code" (route "/s/{code}" # withRequirement "code" "[a-zA-Z0-9]{6,10}")
      # addRoute "graph_edge" (route "/g/{from}..{to}" # withRequirements [ Tuple "from" "[a-z0-9]+", Tuple "to" "[a-z0-9]+" ])
      # addRoute "semver_pkg" (route "/pkg/{name}/v{major}.{minor}.{patch}" # withRequirements [ Tuple "name" "[a-z0-9-]+", Tuple "major" "\\d+", Tuple "minor" "\\d+", Tuple "patch" "\\d+" ])
      # addRoute "coords" (route "/geo/{lat},{lon}" # withRequirements [ Tuple "lat" "-?\\d+(?:\\.\\d+)?", Tuple "lon" "-?\\d+(?:\\.\\d+)?" ])
      # addRoute "webhooks_in" (route "/hooks/{provider}/{event}" # withRequirements [ Tuple "provider" "github|stripe|slack", Tuple "event" "[a-z._-]+" ] # withMethods [ "POST" ])
  in
    c3

buildLargeSuite :: Either String LargeSuite
buildLargeSuite =
  case compileRouter build500RouteCollection of
    Left err -> Left (showCompileError err)
    Right router ->
      let
        httpsCtx = makeContext "" "GET" "localhost" "https" 80 443 "/" []
        adminCtx = makeContext "" "GET" "acme.admin.example.com" "https" 80 443 "/" []
        adminHttpCtx = makeContext "" "GET" "acme.admin.example.com" "http" 80 443 "/" []
        postCtx = makeContext "" "POST" "localhost" "http" 80 443 "/" []
        delCtx = makeContext "" "DELETE" "localhost" "http" 80 443 "/" []
        headCtx = makeContext "" "HEAD" "localhost" "http" 80 443 "/" []
        optCtx = makeContext "" "OPTIONS" "localhost" "http" 80 443 "/" []
        queries =
          [ { label: "500_static_home", ctx: defaultContext, path: "/", redirectable: false }
          , { label: "500_static_deep", ctx: defaultContext, path: "/resources/benchmarks", redirectable: false }
          , { label: "500_static_post", ctx: postCtx, path: "/contact", redirectable: false }
          , { label: "500_static_405", ctx: delCtx, path: "/contact", redirectable: false }
          , { label: "500_static_head_get", ctx: headCtx, path: "/healthz", redirectable: false }
          , { label: "500_static_scheme_ok", ctx: httpsCtx, path: "/metrics", redirectable: false }
          , { label: "500_static_scheme_redir", ctx: defaultContext, path: "/metrics", redirectable: true }
          , { label: "500_static_slash_redir", ctx: defaultContext, path: "/pricing", redirectable: true }
          , { label: "500_api_v1_list_default", ctx: defaultContext, path: "/api/v1/users/list", redirectable: false }
          , { label: "500_api_v1_list_page", ctx: defaultContext, path: "/api/v1/users/list/7", redirectable: false }
          , { label: "500_api_v1_show", ctx: defaultContext, path: "/api/v1/orders/4201", redirectable: false }
          , { label: "500_api_v1_delete", ctx: delCtx, path: "/api/v1/orders/4201", redirectable: false }
          , { label: "500_api_v1_405", ctx: optCtx, path: "/api/v1/orders/4201", redirectable: false }
          , { label: "500_api_v2_nested", ctx: defaultContext, path: "/api/v2/audits/99/items/evt-42.csv", redirectable: false }
          , { label: "500_api_v2_nested_def", ctx: defaultContext, path: "/api/v2/audits/99/items/evt-42", redirectable: false }
          , { label: "500_admin_host_https", ctx: adminCtx, path: "/admin/billing/123/edit", redirectable: false }
          , { label: "500_admin_host_scheme_redir", ctx: adminHttpCtx, path: "/admin/billing/", redirectable: true }
          , { label: "500_admin_host_slash_scheme", ctx: adminHttpCtx, path: "/admin/billing", redirectable: true }
          , { label: "500_content_blog_show", ctx: defaultContext, path: "/fr/blog/bonjour-le-monde.rss", redirectable: false }
          , { label: "500_content_docs_archive", ctx: defaultContext, path: "/ja/docs/2026/12", redirectable: false }
          , { label: "500_shop_unicode_cat", ctx: defaultContext, path: "/shop/books/litt%C3%A9rature/po%C3%A9sie", redirectable: false }
          , { label: "500_shop_unicode_prod", ctx: defaultContext, path: "/shop/electronics/p/EL123456-%C3%A9couteurs-pro", redirectable: false }
          , { label: "500_media_ambig_orig", ctx: defaultContext, path: "/media/cover/sunset-2026-original.jpg", redirectable: false }
          , { label: "500_media_ambig_thumb", ctx: defaultContext, path: "/media/cover/sunset-2026-thumb.jpg", redirectable: false }
          , { label: "500_media_ambig_base", ctx: defaultContext, path: "/media/cover/sunset-2026.jpg", redirectable: false }
          , { label: "500_uuid_match", ctx: defaultContext, path: "/x/deployment/550e8400-e29b-41d4-a716-446655440000", redirectable: false }
          , { label: "500_uuid_action_post", ctx: postCtx, path: "/x/pipeline/550e8400-e29b-41d4-a716-446655440000/restart", redirectable: false }
          , { label: "500_priority_vip", ctx: defaultContext, path: "/legacy/vip/77", redirectable: false }
          , { label: "500_priority_static", ctx: defaultContext, path: "/legacy/status", redirectable: false }
          , { label: "500_priority_generic", ctx: defaultContext, path: "/legacy/old/path/here", redirectable: false }
          , { label: "500_semver", ctx: defaultContext, path: "/pkg/symfony-routing/v8.2.2", redirectable: false }
          , { label: "500_coords", ctx: defaultContext, path: "/geo/48.8566,-2.3522", redirectable: false }
          , { label: "500_catchall", ctx: defaultContext, path: "/unknown/deep/page", redirectable: false }
          ]
        genQueries =
          [ { label: "500_gen_static", ctx: defaultContext, name: "static_developers_benchmarks", params: [] }
          , { label: "500_gen_api_nested", ctx: defaultContext, name: "api_v2_audits_sub", params: [ Tuple "id" (Just "99"), Tuple "itemId" (Just "evt-42"), Tuple "_format" (Just "csv") ] }
          , { label: "500_gen_admin", ctx: defaultContext, name: "admin_billing_edit", params: [ Tuple "tenant" (Just "acme"), Tuple "id" (Just "123") ] }
          , { label: "500_gen_shop_utf8", ctx: defaultContext, name: "shop_books_cat", params: [ Tuple "category" (Just "littérature"), Tuple "subcat" (Just "poésie") ] }
          , { label: "500_gen_semver", ctx: defaultContext, name: "semver_pkg", params: [ Tuple "name" (Just "symfony-routing"), Tuple "major" (Just "8"), Tuple "minor" (Just "2"), Tuple "patch" (Just "2"), Tuple "ref" (Just "tag/v8.2.2") ] }
          ]
      in
        Right { router, queries, genQueries }

-- | Deterministic benchmark workload over the 500-route table (returns checksum so nothing is DCE'd).
runBenchWorkload :: Int -> Either String Int
runBenchWorkload iters = do
  suite <- buildLargeSuite
  let nQ = Array.length suite.queries
  let nG = Array.length suite.genQueries
  let
    stepMatch q acc =
      let
        res =
          if q.redirectable then matchPathRedirectable suite.router q.ctx q.path
          else matchPath suite.router q.ctx q.path
        delta = case res of
          Matched m -> CU.length m.routeName + Array.length m.params * 7
          Redirected r -> CU.length r.path + CU.length r.routeName * 3
          MethodNotAllowed ms -> Array.length ms * 13 + 405
          ResourceNotFound p -> CU.length p + 404
          NoConfiguration -> 500
      in
        (acc * 31 + delta) .&. 0x1FFFFFFF

    stepGen g acc =
      let
        delta = case generateUrl suite.router g.ctx g.name g.params of
          Right u -> CU.length u * 5
          Left _ -> 999
      in
        (acc * 31 + delta) .&. 0x1FFFFFFF

    runIter iter acc
      | iter >= iters = acc
      | otherwise =
          let
            acc1 = foldl (\a q -> stepMatch q a) acc suite.queries
            acc2 = foldl (\a g -> stepGen g a) acc1 suite.genQueries
          in
            runIter (iter + 1) ((acc2 + nQ + nG) .&. 0x1FFFFFFF)
  Right (runIter 0 17)
