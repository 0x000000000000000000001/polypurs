<?php
declare(strict_types=1);

/**
 * Live differential oracle against upstream symfony/routing (v8.2.2).
 *
 * Reconstructs the exact 500-route table and key Symfony Routing conformance
 * fixtures in upstream PHP (CompiledUrlMatcherDumper + CompiledUrlMatcher +
 * RedirectableCompiledUrlMatcher + UrlGenerator + RouteCompiler) and compares
 * every single result line-by-line against purs-symfony-routing's `parity` output.
 *
 * Usage:
 *   php test/verify_symfony_oracle.php <purs-parity-dump-file> [symfony-routing-dir]
 */

$dumpFile = $argv[1] ?? null;
$symfonyDir = $argv[2] ?? (getenv('SYMFONY_ROUTING_DIR') ?: '/tmp/symfony-routing');

if ($dumpFile === null || !is_file($dumpFile)) {
    fwrite(STDERR, "Usage: php test/verify_symfony_oracle.php <purs-parity-dump-file> [symfony-routing-dir]\n");
    exit(2);
}

if (!is_file($symfonyDir . '/Route.php')) {
    fwrite(STDERR, "SKIP: upstream symfony/routing not found at {$symfonyDir}\n");
    exit(0);
}

spl_autoload_register(static function (string $class) use ($symfonyDir): void {
    $prefix = 'Symfony\\Component\\Routing\\';
    if (str_starts_with($class, $prefix)) {
        $file = $symfonyDir . '/' . str_replace('\\', '/', substr($class, strlen($prefix))) . '.php';
        if (is_file($file)) {
            require $file;
        }
    }
});

use Symfony\Component\Routing\Exception\InvalidParameterException;
use Symfony\Component\Routing\Exception\MethodNotAllowedException;
use Symfony\Component\Routing\Exception\MissingMandatoryParametersException;
use Symfony\Component\Routing\Exception\NoConfigurationException;
use Symfony\Component\Routing\Exception\ResourceNotFoundException;
use Symfony\Component\Routing\Exception\RouteCircularReferenceException;
use Symfony\Component\Routing\Exception\RouteNotFoundException;
use Symfony\Component\Routing\Generator\UrlGenerator;
use Symfony\Component\Routing\Generator\UrlGeneratorInterface;
use Symfony\Component\Routing\Matcher\CompiledUrlMatcher;
use Symfony\Component\Routing\Matcher\Dumper\CompiledUrlMatcherDumper;
use Symfony\Component\Routing\Matcher\RedirectableUrlMatcherInterface;
use Symfony\Component\Routing\RequestContext;
use Symfony\Component\Routing\Route;
use Symfony\Component\Routing\RouteCollection;

class OracleRedirectableCompiledMatcher extends CompiledUrlMatcher implements RedirectableUrlMatcherInterface
{
    public function redirect(string $path, string $route, ?string $scheme = null): array
    {
        return [
            '_redirect_path' => $path,
            '_redirect_route' => $route,
            '_redirect_scheme' => $scheme,
        ];
    }
}

// Parse purs parity output into name => detail map
$pursMap = [];
foreach (file($dumpFile, FILE_IGNORE_NEW_LINES) as $line) {
    $pos = strpos($line, ' => ');
    if ($pos !== false) {
        $k = substr($line, 0, $pos);
        $v = substr($line, $pos + 4);
        $pursMap[$k] = $v;
    }
}

function formatParamsCanonical(array $params): string
{
    $pairs = [];
    foreach ($params as $k => $v) {
        if ($k === '_route' || $k === '_route_mapping' || $k === '_redirect_path' || $k === '_redirect_route' || $k === '_redirect_scheme' || $k === '_scheme_redirect') {
            continue;
        }
        $valStr = $v === null ? 'null' : (string) $v;
        $pairs[$k] = $k . '=' . $valStr;
    }
    ksort($pairs);
    return implode(', ', array_values($pairs));
}

function canonicalizePursMatch(string $s): string
{
    if (preg_match('/^(MATCH [^{]+\{|REDIRECT [^{]+\{)(.*)\}$/s', $s, $m)) {
        if ($m[2] === '') {
            return $s;
        }
        $parts = explode(', ', $m[2]);
        sort($parts);
        return $m[1] . implode(', ', $parts) . '}';
    }
    return $s;
}

function runSymfonyMatch(RouteCollection $col, RequestContext $ctx, string $path, bool $redirectable): string
{
    $dumper = new CompiledUrlMatcherDumper($col);
    $compiled = $dumper->getCompiledRoutes();
    $matcher = $redirectable
        ? new OracleRedirectableCompiledMatcher($compiled, clone $ctx)
        : new CompiledUrlMatcher($compiled, clone $ctx);

    try {
        $res = $matcher->match($path);
        if (isset($res['_redirect_path'])) {
            $scheme = $res['_redirect_scheme'] ?? null;
            $schemeRedirect = !empty($res['_scheme_redirect']) ? 'true' : 'false';
            $schemeStr = $scheme === null ? 'null' : $scheme;
            return sprintf(
                'REDIRECT %s route=%s scheme=%s scheme_redirect=%s {%s}',
                $res['_redirect_path'],
                $res['_redirect_route'],
                $schemeStr,
                $schemeRedirect,
                formatParamsCanonical($res)
            );
        }
        return sprintf('MATCH %s {%s}', $res['_route'], formatParamsCanonical($res));
    } catch (MethodNotAllowedException $e) {
        return '405 [' . implode(',', $e->getAllowedMethods()) . ']';
    } catch (NoConfigurationException) {
        return 'NO_CONFIG';
    } catch (ResourceNotFoundException $e) {
        $notFoundPath = preg_match('/^No routes found for "(.*)"\.$/s', $e->getMessage(), $em) ? $em[1] : $path;
        return '404 ' . $notFoundPath;
    }
}

function runSymfonyGen(RouteCollection $col, RequestContext $ctx, string $name, array $params, int $refType = UrlGeneratorInterface::ABSOLUTE_PATH, ?bool $strict = true, ?string $defaultLocale = null): string
{
    $gen = new UrlGenerator($col, clone $ctx, null, $defaultLocale);
    $gen->setStrictRequirements($strict);
    try {
        return 'OK ' . $gen->generate($name, $params, $refType);
    } catch (RouteNotFoundException) {
        return 'ERR RouteNotFound';
    } catch (RouteCircularReferenceException) {
        return 'ERR CircularAlias';
    } catch (MissingMandatoryParametersException) {
        return 'ERR MissingMandatoryParameters';
    } catch (InvalidParameterException) {
        return 'ERR InvalidParameter';
    }
}

function build500Collection(): RouteCollection
{
    $col = new RouteCollection();

    // 1. Static pages (150)
    $col->add('home', new Route('/', ['_controller' => 'Home::index']));
    $col->add('about', new Route('/about', ['_controller' => 'Page::about']));
    $col->add('contact', new Route('/contact', ['_controller' => 'Contact::form'], [], [], '', [], ['GET']));
    $col->add('contact_submit', new Route('/contact', ['_controller' => 'Contact::submit'], [], [], '', [], ['POST']));
    $col->add('pricing', new Route('/pricing/', ['_controller' => 'Page::pricing']));
    $col->add('health', new Route('/healthz', ['_controller' => 'Health::check'], [], [], '', [], ['GET']));
    $col->add('ready', new Route('/readyz', ['_controller' => 'Health::ready'], [], [], '', [], ['GET']));
    $col->add('metrics', new Route('/metrics', ['_controller' => 'Metrics::export'], [], [], '', ['https']));
    $col->add('login_form', new Route('/auth/login', [], [], [], '', ['https'], ['GET']));
    $col->add('login_post', new Route('/auth/login', [], [], [], '', ['https'], ['POST']));

    $sections = ['company', 'legal', 'support', 'features', 'solutions', 'partners', 'careers', 'security', 'compliance', 'developers', 'status', 'community', 'events', 'resources'];
    $pages = ['overview', 'faq', 'guide', 'terms', 'privacy', 'changelog', 'roadmap', 'benchmarks', 'press', 'team'];
    foreach ($sections as $sec) {
        foreach ($pages as $pg) {
            $col->add("static_{$sec}_{$pg}", new Route("/{$sec}/{$pg}", ['_section' => $sec, '_page' => $pg]));
        }
    }

    // 2. REST API v1 & v2 (120)
    $resources = ['users', 'orders', 'products', 'invoices', 'payments', 'customers', 'projects', 'tasks', 'comments', 'reviews', 'notifications', 'webhooks', 'tokens', 'sessions', 'teams', 'roles', 'permissions', 'reports', 'exports', 'audits'];
    $v1Set = array_flip(array_slice($resources, 0, 10));
    foreach ($resources as $res) {
        $v = isset($v1Set[$res]) ? 'v1' : 'v2';
        $p = "/api/{$v}/{$res}";
        $col->add("api_{$v}_{$res}_list", new Route("{$p}/list/{page}", ['page' => '1'], ['page' => '\d+'], [], '', [], ['GET']));
        $col->add("api_{$v}_{$res}_create", new Route($p, ['_action' => 'create'], [], [], '', [], ['POST']));
        $col->add("api_{$v}_{$res}_show", new Route("{$p}/{id}", [], ['id' => '\d+'], [], '', [], ['GET']));
        $col->add("api_{$v}_{$res}_update", new Route("{$p}/{id}", [], ['id' => '\d+'], [], '', [], ['PUT', 'PATCH']));
        $col->add("api_{$v}_{$res}_delete", new Route("{$p}/{id}", [], ['id' => '\d+'], [], '', [], ['DELETE']));
        $col->add("api_{$v}_{$res}_sub", new Route("{$p}/{id}/items/{itemId}.{_format}", ['_format' => 'json'], ['id' => '\d+', 'itemId' => '[a-zA-Z0-9-]+', '_format' => 'json|xml|csv'], [], '', [], ['GET']));
    }

    // 3. Admin (60)
    $mods = ['dashboard', 'users', 'billing', 'catalog', 'inventory', 'shipping', 'discounts', 'analytics', 'settings', 'logs', 'queues', 'caches', 'plugins', 'themes', 'backups'];
    foreach ($mods as $m) {
        $col->add("admin_{$m}_index", new Route("/admin/{$m}/", [], ['tenant' => '[a-z0-9-]+'], [], '{tenant}.admin.example.com', ['https'], ['GET']));
        $col->add("admin_{$m}_edit", new Route("/admin/{$m}/{id}/edit", [], ['tenant' => '[a-z0-9-]+', 'id' => '\d+'], [], '{tenant}.admin.example.com', ['https'], ['GET', 'POST']));
        $col->add("admin_{$m}_export", new Route("/admin/{$m}/export.{_format}", ['_format' => 'csv'], ['tenant' => '[a-z0-9-]+', '_format' => 'csv|xlsx|json'], [], '{tenant}.admin.example.com', ['https']));
        $col->add("admin_{$m}_audit", new Route("/admin/{$m}/{year}/{month}/{id}", [], ['year' => '\d{4}', 'month' => '\d{2}', 'id' => '\d+'], [], '', [], ['GET']));
    }

    // 4. Content (60)
    $channels = ['blog', 'news', 'docs', 'tutorials', 'guides', 'releases', 'stories', 'podcasts', 'videos', 'academy'];
    foreach ($channels as $ch) {
        $col->add("{$ch}_archive", new Route("/{_locale}/{$ch}/{year}/{month}/{page}", ['page' => '1'], ['_locale' => 'en|fr|de|es|ja', 'year' => '\d{4}', 'month' => '\d{2}', 'page' => '\d+']));
        $col->add("{$ch}_show", new Route("/{_locale}/{$ch}/{slug}.{_format}", ['_format' => 'html'], ['_locale' => 'en|fr|de|es|ja', 'slug' => '[a-z0-9-]+', '_format' => 'html|json|rss']));
        $col->add("{$ch}_tag", new Route("/{$ch}/tag/{tag}/{page}", ['page' => '1'], ['tag' => '[a-z0-9_-]+', 'page' => '\d+']));
        $col->add("{$ch}_author", new Route("/{$ch}/author/{username}", [], ['username' => '[a-zA-Z0-9_.-]+']));
        $col->add("{$ch}_feed", new Route("/{$ch}/feed.{_format}", ['_format' => 'xml'], ['_format' => 'xml|atom|json']));
        $col->add("{$ch}_search", new Route("/{$ch}/search/{query}", ['query' => ''], ['query' => '[^/]*'], ['utf8' => true]));
    }

    // 5. Shop (50)
    $verticals = ['books', 'music', 'electronics', 'clothing', 'home', 'sports', 'toys', 'beauty', 'grocery', 'garden'];
    foreach ($verticals as $v) {
        $col->add("shop_{$v}_product", new Route("/shop/{$v}/p/{sku}-{slug}", [], ['sku' => '[A-Z]{2,4}\d{4,8}', 'slug' => '[\p{L}0-9-]+'], ['utf8' => true]));
        $col->add("shop_{$v}_review", new Route("/shop/{$v}/p/{sku}/reviews/{page}", ['page' => '1'], ['sku' => '[A-Z]{2,4}\d{4,8}', 'page' => '\d+']));
        $col->add("shop_{$v}_brand", new Route("/shop/{$v}/brand/{brand}", [], ['brand' => '[\p{L}0-9_ -]+'], ['utf8' => true]));
        $col->add("shop_{$v}_promo", new Route("/shop/{$v}/promo/{code}", [], ['code' => '[A-Z0-9]{4,12}']));
        $col->add("shop_{$v}_cat", new Route("/shop/{$v}/{category}/{subcat}", ['subcat' => 'all'], ['category' => '[\p{L}0-9-]+', 'subcat' => '[\p{L}0-9-]+'], ['utf8' => true]));
    }

    // 6. Ambiguous & Priority (59)
    $mediaNames = ['img', 'vid', 'doc', 'avatar', 'banner', 'icon', 'cover', 'poster', 'slide', 'chart'];
    foreach ($mediaNames as $m) {
        $col->add("media_{$m}_orig", new Route("/media/{$m}/{name}-original.jpg", [], ['name' => '[a-z0-9-]+']));
        $col->add("media_{$m}_thumb", new Route("/media/{$m}/{name}-thumb.jpg", [], ['name' => '[a-z0-9-]+']));
        $col->add("media_{$m}_base", new Route("/media/{$m}/{name}.jpg", [], ['name' => '[a-z0-9-]+']));
    }
    $entities = ['account', 'workspace', 'pipeline', 'cluster', 'deployment', 'secret', 'artifact', 'job', 'runner', 'environment'];
    $uuidRe = '[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}';
    foreach ($entities as $e) {
        $col->add("uuid_{$e}_get", new Route("/x/{$e}/{uuid}", [], ['uuid' => $uuidRe], [], '', [], ['GET']));
        $col->add("uuid_{$e}_action", new Route("/x/{$e}/{uuid}/{action}", [], ['uuid' => $uuidRe, 'action' => 'start|stop|restart|status'], [], '', [], ['POST']));
    }
    $col->add('legacy_generic', new Route('/legacy/{path}', [], ['path' => '.+']), 0);
    $col->add('legacy_vip', new Route('/legacy/vip/{id}', [], ['id' => '\d+']), 10);
    $col->add('legacy_static_override', new Route('/legacy/status', ['_controller' => 'Legacy::status']), 20);
    $col->add('files_download', new Route('/files/{path}', [], ['path' => '.+']));
    $col->add('short_code', new Route('/s/{code}', [], ['code' => '[a-zA-Z0-9]{6,10}']));
    $col->add('graph_edge', new Route('/g/{from}..{to}', [], ['from' => '[a-z0-9]+', 'to' => '[a-z0-9]+']));
    $col->add('semver_pkg', new Route('/pkg/{name}/v{major}.{minor}.{patch}', [], ['name' => '[a-z0-9-]+', 'major' => '\d+', 'minor' => '\d+', 'patch' => '\d+']));
    $col->add('coords', new Route('/geo/{lat},{lon}', [], ['lat' => '-?\d+(?:\.\d+)?', 'lon' => '-?\d+(?:\.\d+)?']));
    $col->add('webhooks_in', new Route('/hooks/{provider}/{event}', [], ['provider' => 'github|stripe|slack', 'event' => '[a-z._-]+'], [], '', [], ['POST']));

    // 7. Catch-all fallback (1 -> 500 total)
    $col->add('fallback_catchall', new Route('/{slug}', ['_controller' => 'Fallback::show'], ['slug' => '(?!api/|admin/|metrics$|contact$).+'], [], '', [], ['GET']), -100);

    return $col;
}

$checked = 0;
$failed = 0;

function assertOracle(string $name, string $symfonyVal, array $pursMap, int &$checked, int &$failed, bool $errorPrefixOnly = false): void
{
    $checked++;
    if (!isset($pursMap[$name])) {
        fwrite(STDERR, "ORACLE MISSING TEST IN PURS OUTPUT: {$name}\n");
        $failed++;
        return;
    }
    $pursVal = $pursMap[$name];
    if ($errorPrefixOnly && str_starts_with($symfonyVal, 'ERR ')) {
        if (!str_starts_with($pursVal, $symfonyVal)) {
            fwrite(STDERR, "ORACLE MISMATCH [{$name}]: symfony=[{$symfonyVal}] purs=[{$pursVal}]\n");
            $failed++;
        }
        return;
    }
    $pursCanon = canonicalizePursMatch($pursVal);
    if ($pursCanon !== $symfonyVal) {
        fwrite(STDERR, "ORACLE MISMATCH [{$name}]:\n  symfony: {$symfonyVal}\n  purs:    {$pursCanon}\n");
        $failed++;
    }
}

// 1. Verify all 38 large 500-route match + generate tests against REAL Symfony CompiledUrlMatcher & UrlGenerator!
$col500 = build500Collection();
assertOracle('500_total_routes', (string) $col500->count(), $pursMap, $checked, $failed);

$dumper500 = new CompiledUrlMatcherDumper($col500);
$compiled500 = $dumper500->getCompiledRoutes();
$gen500 = new UrlGenerator($col500, new RequestContext());

$defaultCtx = new RequestContext();
$httpsCtx = new RequestContext('', 'GET', 'localhost', 'https');
$adminCtx = new RequestContext('', 'GET', 'acme.admin.example.com', 'https');
$adminHttpCtx = new RequestContext('', 'GET', 'acme.admin.example.com', 'http');
$postCtx = new RequestContext('', 'POST');
$delCtx = new RequestContext('', 'DELETE');
$headCtx = new RequestContext('', 'HEAD');
$optCtx = new RequestContext('', 'OPTIONS');

$largeQueries = [
    ['500_static_home', $defaultCtx, '/', false],
    ['500_static_deep', $defaultCtx, '/resources/benchmarks', false],
    ['500_static_post', $postCtx, '/contact', false],
    ['500_static_405', $delCtx, '/contact', false],
    ['500_static_head_get', $headCtx, '/healthz', false],
    ['500_static_scheme_ok', $httpsCtx, '/metrics', false],
    ['500_static_scheme_redir', $defaultCtx, '/metrics', true],
    ['500_static_slash_redir', $defaultCtx, '/pricing', true],
    ['500_api_v1_list_default', $defaultCtx, '/api/v1/users/list', false],
    ['500_api_v1_list_page', $defaultCtx, '/api/v1/users/list/7', false],
    ['500_api_v1_show', $defaultCtx, '/api/v1/orders/4201', false],
    ['500_api_v1_delete', $delCtx, '/api/v1/orders/4201', false],
    ['500_api_v1_405', $optCtx, '/api/v1/orders/4201', false],
    ['500_api_v2_nested', $defaultCtx, '/api/v2/audits/99/items/evt-42.csv', false],
    ['500_api_v2_nested_def', $defaultCtx, '/api/v2/audits/99/items/evt-42', false],
    ['500_admin_host_https', $adminCtx, '/admin/billing/123/edit', false],
    ['500_admin_host_scheme_redir', $adminHttpCtx, '/admin/billing/', true],
    ['500_admin_host_slash_scheme', $adminHttpCtx, '/admin/billing', true],
    ['500_content_blog_show', $defaultCtx, '/fr/blog/bonjour-le-monde.rss', false],
    ['500_content_docs_archive', $defaultCtx, '/ja/docs/2026/12', false],
    ['500_shop_unicode_cat', $defaultCtx, '/shop/books/litt%C3%A9rature/po%C3%A9sie', false],
    ['500_shop_unicode_prod', $defaultCtx, '/shop/electronics/p/EL123456-%C3%A9couteurs-pro', false],
    ['500_media_ambig_orig', $defaultCtx, '/media/cover/sunset-2026-original.jpg', false],
    ['500_media_ambig_thumb', $defaultCtx, '/media/cover/sunset-2026-thumb.jpg', false],
    ['500_media_ambig_base', $defaultCtx, '/media/cover/sunset-2026.jpg', false],
    ['500_uuid_match', $defaultCtx, '/x/deployment/550e8400-e29b-41d4-a716-446655440000', false],
    ['500_uuid_action_post', $postCtx, '/x/pipeline/550e8400-e29b-41d4-a716-446655440000/restart', false],
    ['500_priority_vip', $defaultCtx, '/legacy/vip/77', false],
    ['500_priority_static', $defaultCtx, '/legacy/status', false],
    ['500_priority_generic', $defaultCtx, '/legacy/old/path/here', false],
    ['500_semver', $defaultCtx, '/pkg/symfony-routing/v8.2.2', false],
    ['500_coords', $defaultCtx, '/geo/48.8566,-2.3522', false],
    ['500_catchall', $defaultCtx, '/unknown/deep/page', false],
];

foreach ($largeQueries as [$label, $ctx, $path, $redir]) {
    $matcher = $redir
        ? new OracleRedirectableCompiledMatcher($compiled500, clone $ctx)
        : new CompiledUrlMatcher($compiled500, clone $ctx);
    try {
        $res = $matcher->match($path);
        if (isset($res['_redirect_path'])) {
            $scheme = $res['_redirect_scheme'] ?? null;
            $sr = !empty($res['_scheme_redirect']) ? 'true' : 'false';
            $actual = sprintf('REDIRECT %s route=%s scheme=%s scheme_redirect=%s {%s}', $res['_redirect_path'], $res['_redirect_route'], $scheme === null ? 'null' : $scheme, $sr, formatParamsCanonical($res));
        } else {
            $actual = sprintf('MATCH %s {%s}', $res['_route'], formatParamsCanonical($res));
        }
    } catch (MethodNotAllowedException $e) {
        $actual = '405 [' . implode(',', $e->getAllowedMethods()) . ']';
    } catch (NoConfigurationException) {
        $actual = 'NO_CONFIG';
    } catch (ResourceNotFoundException) {
        $actual = '404 ' . $path;
    }
    assertOracle($label, $actual, $pursMap, $checked, $failed);
}

$largeGenQueries = [
    ['500_gen_static', 'static_developers_benchmarks', []],
    ['500_gen_api_nested', 'api_v2_audits_sub', ['id' => '99', 'itemId' => 'evt-42', '_format' => 'csv']],
    ['500_gen_admin', 'admin_billing_edit', ['tenant' => 'acme', 'id' => '123']],
    ['500_gen_shop_utf8', 'shop_books_cat', ['category' => 'littérature', 'subcat' => 'poésie']],
    ['500_gen_semver', 'semver_pkg', ['name' => 'symfony-routing', 'major' => '8', 'minor' => '2', 'patch' => '2', 'ref' => 'tag/v8.2.2']],
];

foreach ($largeGenQueries as [$label, $rName, $params]) {
    assertOracle($label, 'OK ' . $gen500->generate($rName, $params), $pursMap, $checked, $failed);
}

// 2. Verify tricky RouteCompiler, UrlMatcher, RedirectableUrlMatcher, and UrlGenerator edge cases against live Symfony 8.2.2!
$compilerCases = [
    ['compiler_static', new Route('/foo')],
    ['compiler_single_var', new Route('/foo/{bar}')],
    ['compiler_optional_var', new Route('/foo/{bar}', ['bar' => 'bar'])],
    ['compiler_multi_optional', new Route('/foo/{bar}/{foobar}', ['bar' => 'bar', 'foobar' => ''])],
    ['compiler_only_optional', new Route('/{foo}/{bar}', ['foo' => 'foo', 'bar' => 'bar'])],
    ['compiler_dash_separator', new Route('/foo-{bar}')],
    ['compiler_nested_braces', new Route('/{static{var}static}')],
    ['compiler_adjacent_vars', new Route('/{w}{x}{y}{z}.{_format}', ['z' => 'default-z', '_format' => 'html'], ['y' => '(y|Y)'])],
    ['compiler_format', new Route('/foo/{bar}.{_format}')],
    ['compiler_utf8_explicit', new Route('/{bar}', ['bar' => null], ['bar' => '.'], ['utf8' => true])],
    ['compiler_inline_req_default_important', new Route('/post/{!id<\d+>?1}/{slug<[a-z-]+>?hello}')],
    ['compiler_localized_inline', new Route('/{_locale}/admin', ['_locale' => 'en', '_canonical_route' => 'admin'], ['_locale' => 'en'])],
    ['compiler_sanitize_az', new Route('/item/{id}', [], ['id' => '\A\d+\z'])],
];

foreach ($compilerCases as [$label, $r]) {
    $cr = $r->compile();
    $summary = sprintf(
        'OK prefix=%s regex=%s vars=[%s] hvars=[%s]',
        $cr->getStaticPrefix(),
        $cr->getRegex(),
        implode(',', $cr->getPathVariables()),
        implode(',', $cr->getHostVariables())
    );
    assertOracle($label, $summary, $pursMap, $checked, $failed);
}

// Edge-case matcher & redirector checks
$mkCol = static function (array $defs): RouteCollection {
    $c = new RouteCollection();
    foreach ($defs as [$n, $r, $prio]) {
        $c->add($n, $r, $prio);
    }
    return $c;
};

$edgeMatches = [
    ['match_405_aggregated', $mkCol([['foo1', new Route('/foo', [], [], [], '', [], ['post']), 0], ['foo2', new Route('/foo', [], [], [], '', [], ['put', 'delete']), 0]]), $defaultCtx, '/foo', false],
    ['match_adjacent_all', $mkCol([['test', new Route('/{w}{x}{y}{z}.{_format}', ['z' => 'default-z', '_format' => 'html'], ['y' => 'y|Y']), 0]]), $defaultCtx, '/wwwwwxYZ.xml', false],
    ['match_adjacent_opt', $mkCol([['test', new Route('/{w}{x}{y}{z}.{_format}', ['z' => 'default-z', '_format' => 'html'], ['y' => 'y|Y']), 0]]), $defaultCtx, '/wwwwwxy', false],
    ['match_unicode_byte_vs_utf8', $mkCol([['a', new Route('/{a}', [], ['a' => '.'], ['utf8' => false]), 0], ['b', new Route('/{a}', [], ['a' => '.'], ['utf8' => true]), 0]]), $defaultCtx, '/é', false],
    ['match_host_overrides_two_vars', $mkCol([['b', new Route('/{tenant}/report/{id}', [], [], [], '{id}.{tenant}.example.org'), 0]]), new RequestContext('', 'GET', '1.acme.example.org'), '/other/report/2', false],
    ['match_lookbehind_ok', $mkCol([['a', new Route('/admin/{section}/{id}', [], ['section' => '(?<s>[a-z]+)(?<!x)', 'id' => "(?'i'\\d+)"]), 0]]), $defaultCtx, '/admin/report/42', false],
    ['match_lookahead_slash', $mkCol([['b', new Route('/hello{_}', [], ['_' => '/(?!/)']), 0], ['c', new Route('/hello'), 0]]), $defaultCtx, '/hello/', false],
    ['match_multi_slash_trailing_var_1', $mkCol([['a', new Route('/{slug}/', [], ['slug' => '.+']), 0]]), $defaultCtx, '/members/', false],
    ['match_multi_slash_trailing_var_2', $mkCol([['a', new Route('/{slug}/', [], ['slug' => '.+']), 0]]), $defaultCtx, '/members//', false],
    ['match_multi_slash_empty_var_2', $mkCol([['a', new Route('/docs/{path}/', [], ['path' => '.*']), 0]]), $defaultCtx, '/docs//', false],
    ['match_trailing_req_def_b_empty', $mkCol([['b', new Route('/en-en/{b}', ['b' => 'bbb'], ['b' => '.*']), 0]]), $defaultCtx, '/en-en/', false],
    ['redir_leading_dbl_slash', $mkCol([['foo', new Route('/{path}/edit/', [], ['path' => '.+']), 0]]), $defaultCtx, '//evil.example/edit', true],
    ['redir_leading_backslash', $mkCol([['foo', new Route('/{path}/edit/', [], ['path' => '.+']), 0]]), $defaultCtx, '/\\evil.example/edit', true],
    ['redir_preserves_encoding', $mkCol([['foo', new Route('/foo:bar/'), 0]]), $defaultCtx, '/foo%3Abar', true],
    ['redir_both_variants_no_slash', $mkCol([['a', new Route('/foo/', [], [], [], '', ['https']), 0], ['b', new Route('/foo'), 0]]), $defaultCtx, '/foo', true],
    ['redir_both_variants_with_slash', $mkCol([['a', new Route('/foo/', [], [], [], '', ['https']), 0], ['b', new Route('/foo'), 0]]), $defaultCtx, '/foo/', true],
    ['redir_fallback_add_slash', $mkCol([['foo', new Route('/foo/'), 0], ['bar', new Route('/{name}'), 0]]), $defaultCtx, '/foo', true],
    ['redir_nongreedy_digits', $mkCol([['a', new Route('/{a}', [], ['a' => '\d+']), 0]]), $defaultCtx, '/123/', true],
    ['redir_trailing_req_default', $mkCol([['a', new Route('/fr-fr/{a}', ['a' => 'aaa'], ['a' => '.+']), 0]]), $defaultCtx, '/fr-fr/', true],
];

foreach ($edgeMatches as [$label, $col, $ctx, $path, $redir]) {
    assertOracle($label, runSymfonyMatch($col, $ctx, $path, $redir), $pursMap, $checked, $failed);
}

// Edge-case generator checks
$ctxApp = new RequestContext('/app.php');
$specialChars = "@:[]/()*'\" +,;-._~&\$<>|{}%\\^`!?foo=bar#id";
$edgeGens = [
    ['gen_full_rfc3986_encoding', $mkCol([['test', new Route("/{$specialChars}/{varpath}", [], ['varpath' => '.+']), 0]]), $ctxApp, 'test', ['varpath' => $specialChars, 'query' => $specialChars], UrlGeneratorInterface::ABSOLUTE_PATH, true],
    ['gen_static_dot_segments_encoded', $mkCol([['test', new Route('/dir/../dir/..'), 0]]), $ctxApp, 'test', [], UrlGeneratorInterface::ABSOLUTE_PATH, true],
    ['gen_encoded_slash_preserved', $mkCol([['test', new Route('/dir/{path}/dir2', [], ['path' => '[a-z/]+']), 0]]), $ctxApp, 'test', ['path' => 'foo/bar%2Fbaz'], UrlGeneratorInterface::ABSOLUTE_PATH, true],
    ['gen_host_ipv6_valid', $mkCol([['test', new Route('/dashboard', [], ['domain' => '.+'], [], '{domain}'), 0]]), $ctxApp, 'test', ['domain' => '[::1]'], UrlGeneratorInterface::ABSOLUTE_URL, true],
    ['gen_host_ipv6_invalid', $mkCol([['test', new Route('/dashboard', [], ['domain' => '.+'], [], '{domain}'), 0]]), $ctxApp, 'test', ['domain' => '[::1]:80'], UrlGeneratorInterface::ABSOLUTE_URL, true],
    ['gen_lookaround_stripped', $mkCol([['test', new Route('/{foo}/bar/{baz}', [], ['foo' => '.+(?!$)', 'baz' => '.+?']), 0]]), $ctxApp, 'test', ['foo' => 'a/b', 'baz' => 'c/d/e'], UrlGeneratorInterface::ABSOLUTE_PATH, true],
    ['gen_leading_double_slash_safe', $mkCol([['test', new Route('/{slug}', [], ['slug' => '.+']), 0]]), new RequestContext(''), 'test', ['slug' => '/evil.example'], UrlGeneratorInterface::ABSOLUTE_PATH, true],
    ['gen_fragment_encoded', $mkCol([['test', new Route('/testing'), 0]]), $ctxApp, 'test', ['_fragment' => 'frag ment?/'], UrlGeneratorInterface::ABSOLUTE_PATH, true],
    ['gen_query_defaults_and_override', $mkCol([['user', new Route('/user/{id}', ['_query' => ['page' => 1, 'sort' => 'name']]), 0]]), $ctxApp, 'user', ['id' => '123', '_query' => ['page' => 2, 'sort' => null, 'tags' => ['a', 'b'], 'id' => '456']], UrlGeneratorInterface::ABSOLUTE_PATH, true],
];

foreach ($edgeGens as [$label, $col, $ctx, $rName, $params, $refType, $strict]) {
    assertOracle($label, runSymfonyGen($col, $ctx, $rName, $params, $refType, $strict), $pursMap, $checked, $failed, true);
}

// Relative path oracle checks
$relCases = [
    ['relpath_same_dir', '/same/dir/', '/same/dir/'],
    ['relpath_root_to_file', '/', '/file'],
    ['relpath_extra_to_dir', '/same/dir/extra-file', '/same/dir/'],
    ['relpath_parent', '/parent/dir/', '/parent/'],
    ['relpath_deep_up', '/a/b/', '/x/y/z/'],
    ['relpath_empty_sub', '/a/b/c/', '/a/b/c//'],
    ['relpath_colon_first_seg', '/dir/', '/dir/file:with-colon'],
    ['relpath_colon_nested', '/dir/', '/dir/subdir/file:with-colon'],
    ['relpath_colon_dir', '/dir/', '/dir/:subdir/'],
    ['relpath_backslash', '/dir/file', '/dir/\\\\example.com'],
    ['relpath_space', '/dir/file', '/dir/ //example.com'],
    ['relpath_tab', '/dir/file', "/dir/\t//example.com"],
    ['relpath_unicode', '/special-chars/sp%20ce/1€/mäh/e=mc²', '/special-chars/sp%20ce/1€/<µ>/e=mc²'],
    ['relpath_not_rooted', 'not-rooted', 'dir/file'],
];

foreach ($relCases as [$label, $base, $tgt]) {
    assertOracle($label, UrlGenerator::getRelativePath($base, $tgt), $pursMap, $checked, $failed);
}

// 3. Adversarial hardening regression checks against live Symfony 8.2.2 PHP!
$colAstral = $mkCol([
    ['rocket', new Route("/\u{1F680}/{id}", [], [], ['utf8' => true]), 0],
    ['grin', new Route("/\u{1F600}/{id}", [], [], ['utf8' => true]), 0],
    ['car', new Route("/\u{1F697}/{id}", [], [], ['utf8' => true]), 0],
    ['a_rocket', new Route("/a\u{1F680}/{id}", [], [], ['utf8' => true]), 0],
    ['a_grin', new Route("/a\u{1F600}/{id}", [], [], ['utf8' => true]), 0],
]);

$colLocHost = $mkCol([
    ['about.en', new Route('/{_locale}/about', ['_locale' => 'en', '_canonical_route' => 'about'], ['_locale' => 'en'], [], '{_locale}.example.com'), 0],
]);
$crLocHost = $colLocHost->get('about.en')->compile();
assertOracle(
    'compiler_localized_host_keeps_locale_req',
    sprintf('OK hregex=%s regex=%s', $crLocHost->getHostRegex(), $crLocHost->getRegex()),
    $pursMap,
    $checked,
    $failed
);

$hardeningMatches = [
    ['match_astral_rocket', $colAstral, $defaultCtx, "/\u{1F680}/1", false],
    ['match_astral_grin', $colAstral, $defaultCtx, "/\u{1F600}/2", false],
    ['match_astral_car', $colAstral, $defaultCtx, "/\u{1F697}/3", false],
    ['match_astral_split_rocket', $colAstral, $defaultCtx, "/a\u{1F680}/4", false],
    ['match_astral_split_grin', $colAstral, $defaultCtx, "/a\u{1F600}/5", false],
    ['match_localized_host_mismatch', $colLocHost, new RequestContext('', 'GET', 'fr.example.com'), '/en/about', false],
    ['match_localized_host_ok', $colLocHost, new RequestContext('', 'GET', 'en.example.com'), '/en/about', false],
    ['match_invalid_utf8_ff_u8true', $mkCol([['a', new Route('/{a}', [], ['a' => '.+'], ['utf8' => true]), 0]]), $defaultCtx, '/%FF', false],
    ['match_invalid_utf8_c3_u8true', $mkCol([['a', new Route('/{a}', [], ['a' => '.+'], ['utf8' => true]), 0]]), $defaultCtx, '/%C3', false],
    ['match_invalid_utf8_c3a9_u8false_dot', $mkCol([['a', new Route('/{a}', [], ['a' => '.'], ['utf8' => false]), 0]]), $defaultCtx, '/%C3%A9', false],
    ['match_invalid_utf8_c3a9_u8false_dot2', $mkCol([['a', new Route('/{a}', [], ['a' => '..'], ['utf8' => false]), 0]]), $defaultCtx, '/%C3%A9', false],
    ['match_invalid_utf8_static_u8true_ff', $mkCol([['a', new Route('/ÿ', [], [], ['utf8' => true]), 0]]), $defaultCtx, '/%FF', false],
    ['match_valid_utf8_static_u8true_c3bf', $mkCol([['a', new Route('/ÿ', [], [], ['utf8' => true]), 0]]), $defaultCtx, '/%C3%BF', false],
    ['match_nul_byte_u8false', $mkCol([['a', new Route('/{a}', [], ['a' => '.'], ['utf8' => false]), 0]]), $defaultCtx, '/%00', false],
    ['match_nul_byte_u8true', $mkCol([['a', new Route('/{a}', [], ['a' => '.'], ['utf8' => true]), 0]]), $defaultCtx, '/%00', false],
    ['match_lowercase_pct_dot_seg', $mkCol([['a', new Route('/{a}', [], ['a' => '.+']), 0]]), $defaultCtx, '/foo/%2e%2e/bar', false],
    ['match_lowercase_pct_slash_dot_seg', $mkCol([['a', new Route('/{a}', [], ['a' => '.+']), 0]]), $defaultCtx, '/foo%2f..%2fbar', false],
    ['match_zerolen_plus_empty', $mkCol([['a', new Route('/{x}', [], ['x' => '(?:a?)+']), 0]]), $defaultCtx, '/', false],
    ['match_zerolen_brace_empty', $mkCol([['a', new Route('/{x}', [], ['x' => '(?:a?){1,3}']), 0]]), $defaultCtx, '/', false],
    ['match_zerolen_alt_empty', $mkCol([['a', new Route('/{x}', [], ['x' => '(?:|foo)+']), 0]]), $defaultCtx, '/', false],
    ['match_zerolen_alt_foo', $mkCol([['a', new Route('/{x}', [], ['x' => '(?:|foo)+']), 0]]), $defaultCtx, '/foo', false],
    ['match_inline_ci_en', $mkCol([['a', new Route('/{x}', [], ['x' => '(?i)en|fr']), 0]]), $defaultCtx, '/EN', false],
    ['match_inline_ci_fr', $mkCol([['a', new Route('/{x}', [], ['x' => '(?i)en|fr']), 0]]), $defaultCtx, '/FR', false],
    ['match_inline_ci_toggle_ok', $mkCol([['a', new Route('/{x}', [], ['x' => 'a(?i)b(?-i)c']), 0]]), $defaultCtx, '/aBc', false],
    ['match_inline_ci_toggle_reject', $mkCol([['a', new Route('/{x}', [], ['x' => 'a(?i)b(?-i)c']), 0]]), $defaultCtx, '/aBC', false],
    ['match_host_inline_cs_reject', $mkCol([['a', new Route('/', [], ['sub' => '(?-i)ABC'], [], '{sub}.example.com'), 0]]), new RequestContext('', 'GET', 'abc.example.com'), '/', false],
    ['match_host_inline_cs_ok', $mkCol([['a', new Route('/', [], ['sub' => '(?-i)abc'], [], '{sub}.example.com'), 0]]), new RequestContext('', 'GET', 'abc.example.com'), '/', false],
    ['match_ci_range_underscore_reject', $mkCol([['a', new Route('/{x}', [], ['x' => '(?i:[@-C])']), 0]]), $defaultCtx, '/_', false],
    ['match_ci_range_lower_ok', $mkCol([['a', new Route('/{x}', [], ['x' => '(?i:[@-C])']), 0]]), $defaultCtx, '/a', false],
    ['match_posix_digit_ok', $mkCol([['a', new Route('/{x}', [], ['x' => '[[:digit:]]+']), 0]]), $defaultCtx, '/123', false],
    ['match_posix_digit_reject', $mkCol([['a', new Route('/{x}', [], ['x' => '[[:digit:]]+']), 0]]), $defaultCtx, '/d]', false],
    ['match_posix_neg_digit', $mkCol([['a', new Route('/{x}', [], ['x' => '[[:^digit:]]+']), 0]]), $defaultCtx, '/abc', false],
    ['match_unicode_lu_polish', $mkCol([['a', new Route('/{x}', [], ['x' => '\\p{Lu}+'], ['utf8' => true]), 0]]), $defaultCtx, "/\u{0141}", false],
    ['match_unicode_ll_polish', $mkCol([['a', new Route('/{x}', [], ['x' => '\\p{Ll}+'], ['utf8' => true]), 0]]), $defaultCtx, "/\u{0142}", false],
    ['match_unicode_l_vietnamese', $mkCol([['a', new Route('/{x}', [], ['x' => '\\p{L}+'], ['utf8' => true]), 0]]), $defaultCtx, "/\u{1EBF}", false],
    ['match_unicode_l_reject_greek_qmark', $mkCol([['a', new Route('/{x}', [], ['x' => '\\p{L}+'], ['utf8' => true]), 0]]), $defaultCtx, "/\u{037E}", false],
    ['match_word_boundary_ok', $mkCol([['a', new Route('/{x}', [], ['x' => '.*\\bfoo\\b.*']), 0]]), $defaultCtx, '/bar foo baz', false],
    ['match_word_boundary_reject', $mkCol([['a', new Route('/{x}', [], ['x' => '.*\\bfoo\\b.*']), 0]]), $defaultCtx, '/foobar', false],
    ['match_not_word_boundary_ok', $mkCol([['a', new Route('/{x}', [], ['x' => '.*\\Bfoo\\B.*']), 0]]), $defaultCtx, '/afoob', false],
    ['match_pos_lookahead_ok', $mkCol([['a', new Route('/{x}', [], ['x' => '(?=[a-z]+\\d)[a-z0-9]+']), 0]]), $defaultCtx, '/abc1', false],
    ['match_pos_lookahead_reject', $mkCol([['a', new Route('/{x}', [], ['x' => '(?=[a-z]+\\d)[a-z0-9]+']), 0]]), $defaultCtx, '/abcd', false],
    ['match_pos_lookbehind_ok', $mkCol([['a', new Route('/{x}', [], ['x' => '[a-z0-9]+(?<=\\d)']), 0]]), $defaultCtx, '/abc1', false],
    ['match_pos_lookbehind_reject', $mkCol([['a', new Route('/{x}', [], ['x' => '[a-z0-9]+(?<=\\d)']), 0]]), $defaultCtx, '/abcd', false],
    ['match_important_trailing_var_404', $mkCol([['a', new Route('/{!a}', [], ['a' => '.+']), 0]]), $defaultCtx, '/foo/', false],
    ['redir_important_trailing_var', $mkCol([['a', new Route('/{!a}', [], ['a' => '.+']), 0]]), $defaultCtx, '/foo/', true],
    ['match_important_trailing_var_slash', $mkCol([['a', new Route('/{!a}/', [], ['a' => '.+']), 0]]), $defaultCtx, '/foo//', false],
    ['redir_shadowed_static_urlslash', $mkCol([['dyn', new Route('/hello{_}', [], ['_' => '/(?!/)']), 0], ['stat', new Route('/hello'), 0]]), $defaultCtx, '/hello/', true],
    ['match_shadowed_static_trailing_slash', $mkCol([['dyn', new Route('/{x}'), 0], ['stat', new Route('/foo/'), 0]]), $defaultCtx, '/foo', false],
    ['match_shadowed_root_after_post_root', $mkCol([['catch', new Route('/{p}', [], ['p' => '.*'], [], '', [], ['POST']), 0], ['root', new Route('/'), 0]]), $defaultCtx, '/', false],
    ['match_shadowed_root_after_post_dblslash', $mkCol([['catch', new Route('/{p}', [], ['p' => '.*'], [], '', [], ['POST']), 0], ['root', new Route('/'), 0]]), $defaultCtx, '//', false],
    ['match_static_trailing_slash_dblslash_404', $mkCol([['a', new Route('/foo/'), 0]]), $defaultCtx, '/foo//', false],
    ['redir_static_trailing_slash_dblslash_404', $mkCol([['a', new Route('/foo/'), 0]]), $defaultCtx, '/foo//', true],
    ['redir_static_no_slash_dblslash', $mkCol([['a', new Route('/foo'), 0]]), $defaultCtx, '/foo//', true],
    ['500_catchall_excl_api', $col500, $defaultCtx, '/api/v9/nonexistent', false],
    ['500_catchall_excl_admin', $col500, $defaultCtx, '/admin/nonexistent', false],
    ['500_catchall_excl_metrics', $col500, $defaultCtx, '/metrics', false],
    ['500_catchall_excl_contact', $col500, $delCtx, '/contact', false],
];

foreach ($hardeningMatches as [$label, $col, $ctx, $path, $redir]) {
    assertOracle($label, runSymfonyMatch($col, $ctx, $path, $redir), $pursMap, $checked, $failed);
}

$colCircLoc = new RouteCollection();
$colCircLoc->add('about', new Route('/about'));
$colCircLoc->addAlias('about.fr', 'about.de');
$colCircLoc->addAlias('about.de', 'about.fr');

$colLocFr = $mkCol([['about.fr', new Route('/{_locale}/a-propos', ['_locale' => 'fr', '_canonical_route' => 'about'], ['_locale' => 'fr']), 0]]);
$ctxEmptyLoc = new RequestContext('/app.php');
$ctxEmptyLoc->setParameter('_locale', '');

$colRemoveAlias = new RouteCollection();
$colRemoveAlias->add('a', new Route('/a'));
$colRemoveAlias->addAlias('al', 'a');
$colRemoveAlias->remove('a');
$colRemoveAlias->add('a', new Route('/new'));

$hardeningGens = [
    ['gen_remove_route_cleans_alias', $colRemoveAlias, $ctxApp, 'al', [], UrlGeneratorInterface::ABSOLUTE_PATH, true, null],
    ['gen_circular_localized_alias', $colCircLoc, $ctxApp, 'about', ['_locale' => 'fr'], UrlGeneratorInterface::ABSOLUTE_PATH, true, 'en'],
    ['gen_empty_locale_param_fallback', $colLocFr, $ctxApp, 'about', ['_locale' => ''], UrlGeneratorInterface::ABSOLUTE_PATH, true, 'fr'],
    ['gen_empty_locale_ctx_fallback', $colLocFr, $ctxEmptyLoc, 'about', [], UrlGeneratorInterface::ABSOLUTE_PATH, true, 'fr'],
    ['gen_null_default_empty_path_param', $mkCol([['p', new Route('/foo/{bar}', ['bar' => null], ['bar' => '.*']), 0]]), $ctxApp, 'p', ['bar' => ''], UrlGeneratorInterface::ABSOLUTE_PATH, true, null],
    ['gen_null_default_empty_query_param', $mkCol([['q', new Route('/x', ['a' => null]), 0]]), $ctxApp, 'q', ['a' => ''], UrlGeneratorInterface::ABSOLUTE_PATH, true, null],
    ['gen_empty_default_null_query_param', $mkCol([['q', new Route('/x', ['a' => '']), 0]]), $ctxApp, 'q', ['a' => null], UrlGeneratorInterface::ABSOLUTE_PATH, true, null],
    ['gen_null_default_zero_query_param', $mkCol([['q', new Route('/x', ['a' => null]), 0]]), $ctxApp, 'q', ['a' => '0'], UrlGeneratorInterface::ABSOLUTE_PATH, true, null],
    ['gen_double_encoded_pct252f', $mkCol([['t', new Route('/dir/{path}', [], ['path' => '.+']), 0]]), $ctxApp, 't', ['path' => 'a%252Fb'], UrlGeneratorInterface::ABSOLUTE_PATH, true, null],
    ['gen_cross_boundary_dot_allowed', $mkCol([['t', new Route('/foo/{a}.txt', [], ['a' => '.+']), 0]]), $ctxApp, 't', ['a' => '.'], UrlGeneratorInterface::ABSOLUTE_PATH, true, null],
    ['gen_cross_boundary_dot_rejected', $mkCol([['t', new Route('/foo/{a}.', [], ['a' => '.+']), 0]]), $ctxApp, 't', ['a' => '.'], UrlGeneratorInterface::ABSOLUTE_PATH, true, null],
    ['gen_host_nonstrict_bad_req', $mkCol([['h', new Route('/p', [], ['sub' => '[a-z]+'], [], '{sub}.example.com'), 0]]), $ctxApp, 'h', ['sub' => '123'], UrlGeneratorInterface::ABSOLUTE_URL, false, null],
    ['gen_host_unchecked_bad_req', $mkCol([['h', new Route('/p', [], ['sub' => '[a-z]+'], [], '{sub}.example.com'), 0]]), $ctxApp, 'h', ['sub' => '123'], UrlGeneratorInterface::ABSOLUTE_URL, null, null],
    ['gen_host_nonstrict_forbidden', $mkCol([['h', new Route('/p', [], ['sub' => '.+'], [], '{sub}.example.com'), 0]]), $ctxApp, 'h', ['sub' => 'a#b'], UrlGeneratorInterface::ABSOLUTE_URL, false, null],
    ['gen_host_unchecked_forbidden', $mkCol([['h', new Route('/p', [], ['sub' => '.+'], [], '{sub}.example.com'), 0]]), $ctxApp, 'h', ['sub' => 'a#b'], UrlGeneratorInterface::ABSOLUTE_URL, null, null],
    ['gen_path_nonstrict_dot', $mkCol([['p', new Route('/foo/{x}', [], ['x' => '.+']), 0]]), $ctxApp, 'p', ['x' => '../a'], UrlGeneratorInterface::ABSOLUTE_PATH, false, null],
    ['gen_path_unchecked_dot', $mkCol([['p', new Route('/foo/{x}', [], ['x' => '.+']), 0]]), $ctxApp, 'p', ['x' => '../a'], UrlGeneratorInterface::ABSOLUTE_PATH, null, null],
    ['gen_host_ipv6_mapped_v4', $mkCol([['t', new Route('/dashboard', [], ['domain' => '.+'], [], '{domain}'), 0]]), $ctxApp, 't', ['domain' => '[::ffff:192.0.2.128]'], UrlGeneratorInterface::ABSOLUTE_URL, true, null],
    ['gen_host_ipv6_7groups_dd', $mkCol([['t', new Route('/dashboard', [], ['domain' => '.+'], [], '{domain}'), 0]]), $ctxApp, 't', ['domain' => '[1:2:3:4:5:6:7::]'], UrlGeneratorInterface::ABSOLUTE_URL, true, null],
    ['gen_host_ipv6_8groups_dd_err', $mkCol([['t', new Route('/dashboard', [], ['domain' => '.+'], [], '{domain}'), 0]]), $ctxApp, 't', ['domain' => '[1:2:3:4:5:6:7:8::]'], UrlGeneratorInterface::ABSOLUTE_URL, true, null],
    ['gen_host_ipv6_mapped_bad_octet_err', $mkCol([['t', new Route('/dashboard', [], ['domain' => '.+'], [], '{domain}'), 0]]), $ctxApp, 't', ['domain' => '[::ffff:256.0.0.1]'], UrlGeneratorInterface::ABSOLUTE_URL, true, null],
];

foreach ($hardeningGens as [$label, $col, $ctx, $rName, $params, $refType, $strict, $defLoc]) {
    assertOracle($label, runSymfonyGen($col, $ctx, $rName, $params, $refType, $strict, $defLoc), $pursMap, $checked, $failed, true);
}

// Verify RedirectController & reserved host compile-time rejections vs live Symfony RouteCompiler!
$compileErrChecks = [
    ['compiler_err_host_reserved_controller', new Route('/ok', [], [], [], '{_controller}.example.com'), true],
    ['compiler_err_host_reserved_firewall', new Route('/ok', [], [], [], '{_firewall}.example.com'), true],
    ['compiler_err_host_reserved_firewall_ctx', new Route('/ok', [], [], [], '{_firewall_context}.example.com'), true],
    ['compiler_err_host_mapped_reserved', new Route('/ok', [], [], [], '{sub:_firewall.id}.example.com'), true],
    ['compiler_err_redirect_ctrl_path', new Route('/{path}', ['_controller' => 'Symfony\\Bundle\\FrameworkBundle\\Controller\\RedirectController', 'path' => '/target']), true],
    ['compiler_err_redirect_ctrl_invoke_route', new Route('/{route}', ['_controller' => '\\Symfony\\Bundle\\FrameworkBundle\\Controller\\RedirectController::__invoke', 'route' => 'home']), true],
    ['compiler_err_redirect_ctrl_url_action_path', new Route('/{path}', ['_controller' => 'Symfony\\Bundle\\FrameworkBundle\\Controller\\RedirectController::urlRedirectAction', 'path' => '/t']), true],
    ['compiler_err_redirect_ctrl_host_route', new Route('/ok', ['_controller' => 'Symfony\\Component\\Routing\\Controller\\RedirectController::redirectAction', 'route' => 'home'], [], [], '{route}.example.com'), true],
    ['compiler_redirect_ctrl_both_allows_path', new Route('/{path}', ['_controller' => 'Symfony\\Component\\Routing\\Controller\\RedirectController::__invoke', 'route' => 'home', 'path' => '/t']), false],
    ['compiler_redirect_ctrl_no_target_ok', new Route('/{path}', ['_controller' => 'Symfony\\Component\\Routing\\Controller\\RedirectController']), false],
];
foreach ($compileErrChecks as [$label, $rt, $expectErr]) {
    $checked++;
    if (!isset($pursMap[$label])) {
        fwrite(STDERR, "ORACLE MISSING TEST IN PURS OUTPUT: {$label}\n");
        $failed++;
        continue;
    }
    $phpThrew = false;
    try {
        $rt->compile();
    } catch (\Throwable) {
        $phpThrew = true;
    }
    $pursErr = str_starts_with($pursMap[$label], 'ERR ');
    if ($phpThrew !== $expectErr || $pursErr !== $phpThrew) {
        fwrite(STDERR, "ORACLE COMPILE MISMATCH [{$label}]: phpThrew=" . ($phpThrew ? 'true' : 'false') . " purs={$pursMap[$label]}\n");
        $failed++;
    }
}

echo "SYMFONY_PHP_ORACLE checked={$checked} passed=" . ($checked - $failed) . "/{$checked} failed={$failed}\n";
exit($failed > 0 ? 1 : 0);
