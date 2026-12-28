<?php
declare(strict_types=1);

/**
 * Upstream PHP symfony/routing v8.2.2 benchmark harness running the exact same
 * 500-route table + 33 match queries + 5 URL generation queries per iteration
 * as `purs-symfony-routing bench <iters>`.
 *
 * Usage:
 *   php test/bench_symfony.php <iters> [symfony-routing-dir]
 */

$iters = max(1, (int) ($argv[1] ?? 100));
$symfonyDir = $argv[2] ?? (getenv('SYMFONY_ROUTING_DIR') ?: '/tmp/symfony-routing');

if (!is_file($symfonyDir . '/Route.php')) {
    fwrite(STDERR, "ERROR: upstream symfony/routing not found at {$symfonyDir}\n");
    exit(1);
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

use Symfony\Component\Routing\Exception\MethodNotAllowedException;
use Symfony\Component\Routing\Exception\NoConfigurationException;
use Symfony\Component\Routing\Exception\ResourceNotFoundException;
use Symfony\Component\Routing\Generator\UrlGenerator;
use Symfony\Component\Routing\Matcher\CompiledUrlMatcher;
use Symfony\Component\Routing\Matcher\Dumper\CompiledUrlMatcherDumper;
use Symfony\Component\Routing\Matcher\RedirectableUrlMatcherInterface;
use Symfony\Component\Routing\RequestContext;
use Symfony\Component\Routing\Route;
use Symfony\Component\Routing\RouteCollection;

class BenchRedirectableCompiledMatcher extends CompiledUrlMatcher implements RedirectableUrlMatcherInterface
{
    public function redirect(string $path, string $route, ?string $scheme = null): array
    {
        return ['_redirect_path' => $path, '_redirect_route' => $route, '_redirect_scheme' => $scheme];
    }
}

function build500CollectionBench(): RouteCollection
{
    $col = new RouteCollection();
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

    $mods = ['dashboard', 'users', 'billing', 'catalog', 'inventory', 'shipping', 'discounts', 'analytics', 'settings', 'logs', 'queues', 'caches', 'plugins', 'themes', 'backups'];
    foreach ($mods as $m) {
        $col->add("admin_{$m}_index", new Route("/admin/{$m}/", [], ['tenant' => '[a-z0-9-]+'], [], '{tenant}.admin.example.com', ['https'], ['GET']));
        $col->add("admin_{$m}_edit", new Route("/admin/{$m}/{id}/edit", [], ['tenant' => '[a-z0-9-]+', 'id' => '\d+'], [], '{tenant}.admin.example.com', ['https'], ['GET', 'POST']));
        $col->add("admin_{$m}_export", new Route("/admin/{$m}/export.{_format}", ['_format' => 'csv'], ['tenant' => '[a-z0-9-]+', '_format' => 'csv|xlsx|json'], [], '{tenant}.admin.example.com', ['https']));
        $col->add("admin_{$m}_audit", new Route("/admin/{$m}/{year}/{month}/{id}", [], ['year' => '\d{4}', 'month' => '\d{2}', 'id' => '\d+'], [], '', [], ['GET']));
    }

    $channels = ['blog', 'news', 'docs', 'tutorials', 'guides', 'releases', 'stories', 'podcasts', 'videos', 'academy'];
    foreach ($channels as $ch) {
        $col->add("{$ch}_archive", new Route("/{_locale}/{$ch}/{year}/{month}/{page}", ['page' => '1'], ['_locale' => 'en|fr|de|es|ja', 'year' => '\d{4}', 'month' => '\d{2}', 'page' => '\d+']));
        $col->add("{$ch}_show", new Route("/{_locale}/{$ch}/{slug}.{_format}", ['_format' => 'html'], ['_locale' => 'en|fr|de|es|ja', 'slug' => '[a-z0-9-]+', '_format' => 'html|json|rss']));
        $col->add("{$ch}_tag", new Route("/{$ch}/tag/{tag}/{page}", ['page' => '1'], ['tag' => '[a-z0-9_-]+', 'page' => '\d+']));
        $col->add("{$ch}_author", new Route("/{$ch}/author/{username}", [], ['username' => '[a-zA-Z0-9_.-]+']));
        $col->add("{$ch}_feed", new Route("/{$ch}/feed.{_format}", ['_format' => 'xml'], ['_format' => 'xml|atom|json']));
        $col->add("{$ch}_search", new Route("/{$ch}/search/{query}", ['query' => ''], ['query' => '[^/]*'], ['utf8' => true]));
    }

    $verticals = ['books', 'music', 'electronics', 'clothing', 'home', 'sports', 'toys', 'beauty', 'grocery', 'garden'];
    foreach ($verticals as $v) {
        $col->add("shop_{$v}_product", new Route("/shop/{$v}/p/{sku}-{slug}", [], ['sku' => '[A-Z]{2,4}\d{4,8}', 'slug' => '[\p{L}0-9-]+'], ['utf8' => true]));
        $col->add("shop_{$v}_review", new Route("/shop/{$v}/p/{sku}/reviews/{page}", ['page' => '1'], ['sku' => '[A-Z]{2,4}\d{4,8}', 'page' => '\d+']));
        $col->add("shop_{$v}_brand", new Route("/shop/{$v}/brand/{brand}", [], ['brand' => '[\p{L}0-9_ -]+'], ['utf8' => true]));
        $col->add("shop_{$v}_promo", new Route("/shop/{$v}/promo/{code}", [], ['code' => '[A-Z0-9]{4,12}']));
        $col->add("shop_{$v}_cat", new Route("/shop/{$v}/{category}/{subcat}", ['subcat' => 'all'], ['category' => '[\p{L}0-9-]+', 'subcat' => '[\p{L}0-9-]+'], ['utf8' => true]));
    }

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
    $col->add('fallback_catchall', new Route('/{slug}', ['_controller' => 'Fallback::show'], ['slug' => '(?!api/|admin/|metrics$|contact$).+'], [], '', [], ['GET']), -100);

    return $col;
}

$col = build500CollectionBench();
$dumper = new CompiledUrlMatcherDumper($col);
$compiled = $dumper->getCompiledRoutes();

$defaultCtx = new RequestContext();
$httpsCtx = new RequestContext('', 'GET', 'localhost', 'https');
$adminCtx = new RequestContext('', 'GET', 'acme.admin.example.com', 'https');
$adminHttpCtx = new RequestContext('', 'GET', 'acme.admin.example.com', 'http');
$postCtx = new RequestContext('', 'POST');
$delCtx = new RequestContext('', 'DELETE');
$headCtx = new RequestContext('', 'HEAD');
$optCtx = new RequestContext('', 'OPTIONS');

$matcherPlain = new CompiledUrlMatcher($compiled, $defaultCtx);
$matcherRedir = new BenchRedirectableCompiledMatcher($compiled, $defaultCtx);
$gen = new UrlGenerator($col, $defaultCtx);

$queries = [
    [$defaultCtx, '/', false],
    [$defaultCtx, '/resources/benchmarks', false],
    [$postCtx, '/contact', false],
    [$delCtx, '/contact', false],
    [$headCtx, '/healthz', false],
    [$httpsCtx, '/metrics', false],
    [$defaultCtx, '/metrics', true],
    [$defaultCtx, '/pricing', true],
    [$defaultCtx, '/api/v1/users/list', false],
    [$defaultCtx, '/api/v1/users/list/7', false],
    [$defaultCtx, '/api/v1/orders/4201', false],
    [$delCtx, '/api/v1/orders/4201', false],
    [$optCtx, '/api/v1/orders/4201', false],
    [$defaultCtx, '/api/v2/audits/99/items/evt-42.csv', false],
    [$defaultCtx, '/api/v2/audits/99/items/evt-42', false],
    [$adminCtx, '/admin/billing/123/edit', false],
    [$adminHttpCtx, '/admin/billing/', true],
    [$adminHttpCtx, '/admin/billing', true],
    [$defaultCtx, '/fr/blog/bonjour-le-monde.rss', false],
    [$defaultCtx, '/ja/docs/2026/12', false],
    [$defaultCtx, '/shop/books/litt%C3%A9rature/po%C3%A9sie', false],
    [$defaultCtx, '/shop/electronics/p/EL123456-%C3%A9couteurs-pro', false],
    [$defaultCtx, '/media/cover/sunset-2026-original.jpg', false],
    [$defaultCtx, '/media/cover/sunset-2026-thumb.jpg', false],
    [$defaultCtx, '/media/cover/sunset-2026.jpg', false],
    [$defaultCtx, '/x/deployment/550e8400-e29b-41d4-a716-446655440000', false],
    [$postCtx, '/x/pipeline/550e8400-e29b-41d4-a716-446655440000/restart', false],
    [$defaultCtx, '/legacy/vip/77', false],
    [$defaultCtx, '/legacy/status', false],
    [$defaultCtx, '/legacy/old/path/here', false],
    [$defaultCtx, '/pkg/symfony-routing/v8.2.2', false],
    [$defaultCtx, '/geo/48.8566,-2.3522', false],
    [$defaultCtx, '/unknown/deep/page', false],
];

$genQueries = [
    ['static_developers_benchmarks', []],
    ['api_v2_audits_sub', ['id' => '99', 'itemId' => 'evt-42', '_format' => 'csv']],
    ['admin_billing_edit', ['tenant' => 'acme', 'id' => '123']],
    ['shop_books_cat', ['category' => 'littérature', 'subcat' => 'poésie']],
    ['semver_pkg', ['name' => 'symfony-routing', 'major' => '8', 'minor' => '2', 'patch' => '2', 'ref' => 'tag/v8.2.2']],
];

$nQ = count($queries);
$nG = count($genQueries);
$acc = 17;

for ($iter = 0; $iter < $iters; $iter++) {
    foreach ($queries as [$ctx, $path, $redir]) {
        $m = $redir ? $matcherRedir : $matcherPlain;
        $m->setContext($ctx);
        try {
            $res = $m->match($path);
            if (isset($res['_redirect_path'])) {
                $delta = strlen($res['_redirect_path']) + strlen($res['_redirect_route']) * 3;
            } else {
                $paramCount = 0;
                foreach ($res as $k => $_) {
                    if ($k !== '_route' && $k !== '_route_mapping') {
                        $paramCount++;
                    }
                }
                $delta = strlen($res['_route']) + $paramCount * 7;
            }
        } catch (MethodNotAllowedException $e) {
            $delta = count($e->getAllowedMethods()) * 13 + 405;
        } catch (NoConfigurationException) {
            $delta = 500;
        } catch (ResourceNotFoundException) {
            $delta = strlen($path) + 404;
        }
        $acc = ($acc * 31 + $delta) & 0x1FFFFFFF;
    }

    foreach ($genQueries as [$name, $params]) {
        $u = $gen->generate($name, $params);
        $acc = ($acc * 31 + strlen($u) * 5) & 0x1FFFFFFF;
    }

    $acc = ($acc + $nQ + $nG) & 0x1FFFFFFF;
}

echo "BENCH iters={$iters} checksum={$acc}\n";
