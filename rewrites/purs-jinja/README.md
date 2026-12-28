# purs-jinja

A 100% pure, zero-FFI PureScript implementation of the Jinja2 template engine (lexer, parser, inheritance compiler, filter/test runtime, HTML autoescaper, and streaming renderer) compiling cleanly across `purjs` (JavaScript/V8), `gopurs` (Go), and `purust` (Rust).

## Features

- **Lexer (`Jinja.Lexer`)**: `{{ ... }}`, `{% ... %}`, `{# ... #}`, whitespace control (`{{-`, `-}}`, `{%-`, `-%}`, `{#-`, `-#}`), literal `{% raw %}...{% endraw %}` blocks, CRLF normalization and Jinja2 default trailing-newline trimming, string escapes, int/float literals, and full operator tokenization.
- **Parser (`Jinja.Parser`, `Jinja.Ast`)**: Full Jinja2 3.1.6 operator precedence, ternary `a if cond else b` (and `a if cond`), chained comparisons, list/dict literals, attribute/subscript/slice access (`arr[1:4]`, `arr[::-1]`), filter pipelines with positional and keyword arguments, `is` / `is not` tests, `if`/`elif`/`else`/`endif`, `for` with tuple unpacking, `if` filtering, `else`, and full `loop.*` context (`index`, `index0`, `revindex`, `revindex0`, `first`, `last`, `length`, `previtem`, `nextitem`, `cycle`), `set` / block `set`, `filter` blocks, `extends`, `block`/`endblock`, `include` (including `ignore missing`), `macro`/`endmacro`, and `call`/`endcall` (`caller()`).
- **Compiler (`Jinja.Compiler`)**: Pre-compiles a `Map String String` template loader ONCE into a `CompiledEnv`, coalescing adjacent static text chunks, resolving multi-level `{% extends %}` inheritance chains and `super()` block stacks, and collecting child preambles and macros ahead of render time.
- **Filters & Tests (`Jinja.Filters`, `Jinja.Value`)**:
  - 35+ built-in filters: `escape`/`e`, `safe`, `upper`, `lower`, `capitalize`, `title`, `trim`, `replace`, `join`, `length`/`count`, `default`/`d`, `int`, `float`, `round` (with FMA-safe exact tie-breaking banker's rounding, `ceil`, and `floor`), `abs`, `first`, `last`, `reverse`, `sort` (stable, `reverse`, `case_sensitive`, dotted/comma `attribute`), `batch`, `slice`, `truncate`, `indent`, `wordcount`, `list`, `string`, `map`, `select`, `reject`, `selectattr`, `rejectattr`, `tojson` (HTML-safe sorted JSON), `attr`, `items`, `sum`, `min`, `max`, `unique`.
  - Built-in tests: `defined`, `undefined`, `none`, `even`, `odd`, `divisibleby`, `string`, `number`, `integer`, `float`, `boolean`, `mapping`, `sequence`, `iterable`, `truthy`/`true`, `falsy`/`false`, `eq`/`equalto`, `ne`, `lt`/`lessthan`, `le`, `gt`/`greaterthan`, `ge`, `in`, `lower`, `upper`, `escaped`.
  - MarkupSafe-compatible HTML autoescaping (`&`, `<`, `>`, `"`, `'` -> `&amp;`, `&lt;`, `&gt;`, `&#34;`, `&#39;`) with a zero-allocation fast path for clean strings and a `JMarkup` safe value type.
- **Fast Streaming Evaluator (`Jinja.Eval`)**:
  - Pure (closure-free, zero-`Either`-boxing) expression evaluator over an immutable lexical scope chain.
  - `ST.for`-based statement execution streaming directly into a single flat `STArray String` output buffer, with direct streaming for `{{ macro(...) }}`, `{{ super() }}`, and `{{ caller(...) }}`.
  - Pre-indexed `JDict` with O(log n) `Map` lookups while preserving insertion order.

## Verification

Run the complete test and differential oracle suite:

```bash
./test.sh
```

- PureScript unit smoke suite: **9 / 9 passed**
- Differential oracle (`test/diff_jinja.py`) against real CPython **Jinja2 3.1.6**: **130 / 130 exact byte-for-byte HTML matches** across `purjs`, `gopurs`, and `purust`.
- Realistic multi-template catalog benchmark (`fixtures/bench_templates.json`, `catalog.html`, 240 products -> 151,540 bytes HTML): **100% byte-for-byte identical** (`sha256=11364d24608d4759`) across CPython Jinja2 3.1.6, `purjs`, `gopurs`, and `purust`.

## Building Multi-Backend Targets

Standard `spago.yaml` plus `build/{gopurs,purust}/spago.yaml` allow compiling directly with `purjs`, `gopurs`, and `purust` with zero custom FFI files.
