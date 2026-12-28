#!/usr/bin/env python3
"""
Generate deterministic realistic multi-template web application benchmark fixtures
for purs-jinja vs CPython Jinja2 3.1.6:
- base.html: HTML5 layout with blocks, macros, header/footer includes
- partials/header.html: navigation bar, active route check, escaped user greeting
- partials/footer.html: footer links and store metadata
- catalog.html: extends base.html, uses super(), call(), macros, conditionals,
  filters, autoescaping, loops over 240 realistic products with mixed payloads
"""

import json
import os

BASE_HTML = """<!DOCTYPE html>
<html lang="{{ site.lang }}">
<head>
  <meta charset="utf-8">
  <title>{% block title %}{{ site.name }}{% endblock %}</title>
  <meta name="description" content="{{ site.tagline | truncate(120) }}">
</head>
<body class="theme-{{ site.theme | lower }}">
{% include "partials/header.html" %}
<main id="app" data-env="{{ site.env | upper }}">
{% block content %}{% endblock %}
</main>
{% include "partials/footer.html" %}
</body>
</html>
"""

HEADER_HTML = """<header class="site-header">
  <div class="brand"><a href="/">{{ site.name | trim }}</a></div>
  <nav aria-label="Main">
    <ul>
{%- for item in nav %}
      <li class="{% if item.id == current_page %}active{% else %}item{% endif %}">
        <a href="{{ item.href }}">{{ item.label | title }}</a>
      </li>
{%- endfor %}
    </ul>
  </nav>
  <div class="user-box">
    {% if user.authenticated -%}
      <span class="greeting">Welcome, {{ user.display_name | trim }} ({{ user.role | upper }})</span>
    {%- else -%}
      <a href="/login">Sign in</a>
    {%- endif %}
  </div>
</header>
"""

FOOTER_HTML = """<footer class="site-footer">
  <p>&copy; {{ site.year }} {{ site.company }} &middot; {{ site.region | upper }}</p>
  <ul class="footer-links">
{%- for link in footer_links %}
    <li><a href="{{ link.url }}">{{ link.label }}</a>{% if not loop.last %} | {% endif %}</li>
{%- endfor %}
  </ul>
</footer>
"""

CATALOG_HTML = """{% extends "base.html" %}
{% set section_slug = "product-catalog" %}
{% block title %}{{ page_title }} - {{ super() }}{% endblock %}

{% macro status_badge(in_stock, stock) -%}
  {%- if not in_stock -%}
    <span class="badge badge-out">Out of Stock</span>
  {%- elif stock < 10 -%}
    <span class="badge badge-low">Low ({{ stock }})</span>
  {%- else -%}
    <span class="badge badge-ok">In Stock ({{ stock }})</span>
  {%- endif -%}
{%- endmacro %}

{% macro card(heading, subtitle='') -%}
<article class="promo-card">
  <header><h3>{{ heading | trim }}</h3>{% if subtitle %}<small>{{ subtitle }}</small>{% endif %}</header>
  <div class="promo-body">{{ caller() }}</div>
</article>
{%- endmacro %}

{% block content %}
<section class="dashboard-kpis" id="{{ section_slug }}">
  <h1>{{ page_title }}</h1>
  <div class="kpi-grid">
    <div class="kpi"><strong>Total SKUs:</strong> {{ products | length }}</div>
    <div class="kpi"><strong>In Stock:</strong> {{ products | selectattr('in_stock') | list | length }}</div>
    <div class="kpi"><strong>Out of Stock:</strong> {{ products | rejectattr('in_stock') | list | length }}</div>
    <div class="kpi"><strong>Featured:</strong> {{ products | selectattr('featured') | list | length }}</div>
  </div>
</section>

<section class="featured-strip">
  <h2>Featured Highlights</h2>
  <div class="cards">
{%- for p in products if p.featured %}
  {% call card(p.name, p.vendor.name ~ ' / ' ~ (p.category | upper)) %}
    <p class="desc">{{ p.description | truncate(80) }}</p>
    <p class="meta">
      <span class="sku">{{ p.sku }}</span>
      <span class="price">${{ p.price | round(2) }}</span>
      {{ status_badge(p.in_stock, p.stock) }}
    </p>
    <p class="tags">Tags: {{ p.tags | join(', ') }}</p>
  {% endcall %}
{%- endfor %}
  </div>
</section>

<section class="catalog-table-wrap">
  <h2>Full Inventory ({{ products | length }} items)</h2>
  <table class="catalog">
    <thead>
      <tr>
        <th>#</th>
        <th>SKU</th>
        <th>Product</th>
        <th>Category</th>
        <th>Vendor</th>
        <th>Price</th>
        <th>Rating</th>
        <th>Status</th>
        <th>Tags</th>
      </tr>
    </thead>
    <tbody>
{%- for p in products %}
      <tr class="{{ loop.cycle('row-odd', 'row-even') }}{% if loop.first %} first-row{% endif %}{% if loop.last %} last-row{% endif %}" data-id="{{ p.id }}">
        <td>{{ loop.index }}</td>
        <td><code>{{ p.sku | upper }}</code></td>
        <td>
          <a href="/p/{{ p.sku | lower }}">{{ p.name | trim }}</a>
          {% if p.discount > 0 -%}<em class="sale">-{{ p.discount }}%</em>{%- endif %}
          <div class="summary">{{ p.description | replace('  ', ' ') | truncate(64) }}</div>
        </td>
        <td>{{ p.category | title }}</td>
        <td>{{ p.vendor.name }} ({{ p.vendor.country | default('US') }})</td>
        <td class="num">${{ p.price | round(2) }}</td>
        <td class="num">{{ p.rating | round(1) }} / 5.0</td>
        <td>{{ status_badge(p.in_stock, p.stock) }}</td>
        <td>{{ p.tags | join(' / ') }}</td>
      </tr>
{%- endfor %}
    </tbody>
  </table>
</section>
<script type="application/json" id="catalog-meta">{{ meta | tojson }}</script>
{% endblock %}
"""


def build_context(num_products=240):
    categories = ["hardware", "audio-gear", "networking", "accessories", "displays", "storage"]
    vendors = [
        {"name": "Acme & Sons", "country": "US"},
        {"name": "Kuroda <Labs>", "country": "JP"},
        {"name": "Nordic 'Pulse'", "country": "SE"},
        {"name": "Helios Systems", "country": "DE"},
        {"name": "Vanguard Tech", "country": "FR"},
    ]
    tag_pool = ["new", "pro", "usb-c", "wireless", "eco", "compact", "studio", "enterprise"]

    products = []
    for i in range(1, num_products + 1):
        cat = categories[(i - 1) % len(categories)]
        vendor = vendors[(i - 1) % len(vendors)]
        in_stock = (i % 7) != 0
        stock = 0 if not in_stock else ((i * 13) % 85) + 1
        featured = (i % 15) == 1
        discount = 15 if (i % 6) == 0 else (10 if (i % 10) == 0 else 0)
        # Exact binary-friendly decimal prices & ratings for cross-backend float determinism
        price = round(19.5 + ((i * 37) % 480) + ((i % 4) * 0.25), 2)
        rating = round(3.0 + ((i % 20) * 0.1), 1)
        special = ' "Pro" & <v2>' if (i % 5) == 0 else (" 'Lite'" if (i % 9) == 0 else "")
        name = f"  PolyDevice {cat.upper()} Model-{i:03d}{special}  "
        desc = (
            f"Precision engineered {cat} unit #{i} by {vendor['name']} featuring "
            f"low-latency DSP, modular chassis & thermal guard for demanding 24/7 workflows."
        )
        tags = [tag_pool[(i + k) % len(tag_pool)] for k in range(3)]
        products.append({
            "id": i,
            "sku": f"pd-{cat[:3]}-{i:04d}",
            "name": name,
            "category": cat,
            "vendor": vendor,
            "description": desc,
            "price": price,
            "discount": discount,
            "rating": rating,
            "stock": stock,
            "in_stock": in_stock,
            "featured": featured,
            "tags": tags,
        })

    return {
        "page_title": "Inventory & Catalog Dashboard",
        "current_page": "catalog",
        "site": {
            "name": "PolyStore HQ",
            "lang": "en",
            "theme": "Slate",
            "env": "production",
            "year": 2026,
            "company": "PolyStore & Co. <Global>",
            "region": "eu-west",
            "tagline": "Fast multi-backend commerce & inventory portal built for high-throughput HTML rendering.",
        },
        "user": {
            "authenticated": True,
            "display_name": "  Ada <Lovelace>  ",
            "role": "admin",
        },
        "nav": [
            {"id": "home", "href": "/", "label": "home"},
            {"id": "catalog", "href": "/catalog", "label": "product catalog"},
            {"id": "orders", "href": "/orders", "label": "orders & billing"},
            {"id": "analytics", "href": "/analytics", "label": "analytics"},
            {"id": "settings", "href": "/settings", "label": "settings"},
        ],
        "footer_links": [
            {"url": "/privacy", "label": "Privacy Policy"},
            {"url": "/terms", "label": "Terms & Conditions"},
            {"url": "/status", "label": "System Status"},
            {"url": "/docs", "label": "API Docs"},
        ],
        "meta": {
            "total": num_products,
            "version": "2026.12",
            "escape_check": "<script>&'\"",
            "active": True,
        },
        "products": products,
    }


def main():
    out_dir = os.path.dirname(os.path.abspath(__file__))
    templates = {
        "base.html": BASE_HTML,
        "partials/header.html": HEADER_HTML,
        "partials/footer.html": FOOTER_HTML,
        "catalog.html": CATALOG_HTML,
    }
    ctx = build_context(240)
    with open(os.path.join(out_dir, "bench_templates.json"), "w", encoding="utf-8") as f:
        json.dump(templates, f, indent=2, ensure_ascii=False)
    with open(os.path.join(out_dir, "bench_context.json"), "w", encoding="utf-8") as f:
        json.dump(ctx, f, ensure_ascii=False)
    print(f"Generated bench_templates.json ({len(templates)} templates) and bench_context.json ({len(ctx['products'])} products)")


if __name__ == "__main__":
    main()
