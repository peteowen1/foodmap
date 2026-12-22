# CLAUDE.md

An R package that scrapes restaurant guides, geocodes venues, and exports KML for Google My Maps import. The pipeline is `create_food_map()`: scrape (`scrape_restaurants(city, source)` / `scrape_all_sources()`), `deduplicate_restaurants()`, `geocode_restaurants()`, `export_kml()` / `export_csv()`. The scrapers in `R/scrape_*.R` show the supported sources and cities.

## Development

`devtools::load_all()`, `devtools::document()`, `devtools::check()`, `devtools::test()`. CI runs `R CMD check` on push/PR to `main`.

## Git workflow

Solo repo: commit and push **directly to `main`**, no pull request or feature branch. This overrides the PR-only rule in the global `~/.claude/CLAUDE.md`. Still only commit/push when explicitly asked.

## Gotchas

- Broadsheet does not use `<script id="__NEXT_DATA__">`; its scraper cascades API, then RSC payload extraction, then chromote.
- Michelin pages are parsed in `callr` worker batches (15 URLs or fewer) to isolate libxml2 segfaults from the parent R process.
- `export_diagnostics()` writes `{city}_diagnostics.csv` of rows missing key fields; use it to drive manual fixes via `inst/extdata/manual_excludes.csv`.
- `use_cache = TRUE` stores HTTP responses in `cache/` (24h expiry, `cached_fetch()` in `R/cache.R`); Good Food Guide is excluded because it uses chromote.

### Geocoding

Two backends, selected via `geocode_restaurants(provider = ...)`:

- **`"osm"` (default)**: free OpenStreetMap Nominatim. No API key, no surprise bills, ~1 req/sec (`NOMINATIM_RATE_LIMIT_SECS = 1.1`). Weaker than Google for restaurant-by-name queries (~50–70% hit rate vs ~95%); strong on street addresses. Implementation in `R/geocode_nominatim.R`.
- **`"google"`**: Google Places API (New) Text Search. Requires `GOOGLE_PLACES_API_KEY`. Pay-per-call (Text Search Pro tier, ~A$0.015–0.048/call). Rate-limited via `RATE_LIMIT_SECS` (0.2s). Use only when explicitly needed: never use as an auto-fallback.

**There is no automatic fallback between backends.** A miss on the chosen provider leaves the row's coords as `NA` and prints a warning. This is the budget guarantee.

**OSM-only address-only retry**: when the name+address+suburb query misses, the loop retries with an address-only query (dropping the venue name). Nominatim is much stronger on pure addresses than venue names: a venue often has a building node even when its name isn't tagged. The retry costs +1.1s wall-clock but $0 (OSM only: gated by `provider == "osm"` so it never fires for Google).

Query format (both backends): `"{name} {address} {suburb} {state} {country}"`, built by `build_geocode_query()`. Idempotent: skips rows that already have coordinates. AGFG scraper can fetch coords from JSON-LD detail pages, reducing API usage for either backend.

### Parsed-tibble caching

Layered above the HTML cache. When `scrape_restaurants(use_parsed_cache = TRUE, use_cache = TRUE)` (both default to TRUE / honored only together), the parsed tibble output of each scraper call is saved to `cache/parsed/{source}_{city}.rds` with a sidecar `{source}_{city}.manifest.json` listing every HTML cache file the scrape touched. Subsequent runs check the manifest: if every tracked HTML file still exists with matching mtime, the parsed tibble is returned without re-parsing.

URL tracking is automatic: `cached_fetch()` calls `cache_track_record(url)` after every retrieval, and `cached_scrape()` activates the tracker around the expression eval. Chromote-driven scrapers (Good Food Guide, Broadsheet fallback) bypass `cached_fetch()`, so their URL list is empty and the cache falls back to a 24h TTL on the parsed file itself.

Storage format: RDS (justified per the data-conventions carve-out for R-specific object types: tibbles carry class metadata and source-typed columns that don't round-trip cleanly through CSV/parquet without a schema declaration). The cache is internal and never shipped externally.

Disable per-run with `scrape_all_sources(use_parsed_cache = FALSE)` or by setting `use_cache = FALSE` (which implicitly disables the parsed cache too: fresh HTTP means fresh parse).

## Committed CI fixtures (`inst/extdata/`)

`inst/extdata/*` is **deliberately tracked** (see `.gitignore`'s `!inst/extdata/*.csv`): a narrow exception to the "bulk data stays out of git" rule. These are small, deterministic baselines CI loads when its environment can't reproduce local coverage:

- `expected_counts.csv`: per-city venue-count floors for `assert_venue_count()`.
- `geocodes_seed.csv`: Google-quality coordinate baseline. CI starts on a cold cache + lower-yield Nominatim, so without it sydney/honolulu drop below floor. `geocode_cache_apply()` layers the live run cache over it.
- `michelin_snapshots/*.rds`: Michelin results captured locally, used when Michelin's WAF blocks CI's datacenter IP.

Refresh `geocodes_seed.csv` by copying `cache/geocodes.csv` after a local run; refresh the Michelin snapshots via `analysis/refresh_michelin_snapshot.R`. Bulk analytics data still belongs in Releases, not git.

## Conventions

- All user-facing messages use `cli`; tibble in, tibble out at every pipeline stage.
- API key from `GOOGLE_PLACES_API_KEY` or the function argument.
- All scrapers report parse failure counts (not silent).
- `analysis/` and `debug/` are ad-hoc scripts, not part of the package; `cache/` is gitignored.
