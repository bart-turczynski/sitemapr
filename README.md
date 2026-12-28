
<!-- README.md is generated from README.Rmd. Please edit that file -->

# sitemapr <img src="man/figures/logo.png" align="right" height="139" alt="hex logo, white on black" />

<!-- badges: start -->

[![r-universe](https://bart-turczynski.r-universe.dev/sitemapr/badges/version)](https://bart-turczynski.r-universe.dev/sitemapr)
[![Pipeline](https://gitlab.com/bart-turczynski/sitemapr/badges/main/pipeline.svg)](https://gitlab.com/bart-turczynski/sitemapr/-/pipelines)
[![Coverage](https://gitlab.com/bart-turczynski/sitemapr/badges/main/coverage.svg)](https://gitlab.com/bart-turczynski/sitemapr/-/pipelines)
[![Docs](https://img.shields.io/website?url=https%3A%2F%2Fbart-turczynski.gitlab.io%2Fsitemapr%2F&label=docs&logo=gitlab&logoColor=white&up_message=pkgdown&up_color=1f75cb)](https://bart-turczynski.gitlab.io/sitemapr/)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![Project Status:
Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
<!-- No DOI yet. Each CRAN release is archived on Zenodo through a GitHub
     Release on the read-only mirror (step 14 of seor's
     design/release-checklist.md). The DOI badge (slot 11 of seor's
     design/fleet-standard.md) joins after the first archive, once doi.org
     resolves the concept DOI. It links that DOI directly, never through
     Zenodo's latestdoi badge. -->
[![Zenodo](https://img.shields.io/badge/Zenodo-all_software-1682D4?logo=zenodo&logoColor=white)](https://zenodo.org/search?q=metadata.creators.person_or_org.identifiers.identifier:0000-0002-8788-7980)
[![OpenSSF Best
Practices](https://www.bestpractices.dev/projects/13552/badge)](https://www.bestpractices.dev/projects/13552)
[![License](https://img.shields.io/gitlab/license/bart-turczynski%2Fsitemapr)](https://gitlab.com/bart-turczynski/sitemapr/-/blob/main/LICENSE.md)
[![Last
commit](https://img.shields.io/gitlab/last-commit/bart-turczynski%2Fsitemapr)](https://gitlab.com/bart-turczynski/sitemapr/-/commits/main)
<!-- badges: end -->

sitemapr is a deterministic toolkit for reading and validating XML,
text, and index sitemaps against the [Sitemap Protocol
0.9](https://www.sitemaps.org/protocol.html) and the related W3C and RFC
standards. It parses sitemap sources into tidy tibbles, expands sitemap
indexes, discovers a site’s sitemaps from its root URL, and reports
schema and protocol findings with stable, reproducible output.

> **Status: experimental.** The package works and is covered by an
> extensive test suite, but the API may still change without deprecation
> and it is not yet on CRAN. Pin a commit or tag if you depend on it.

## Installation

sitemapr is not on CRAN yet. Install it from r-universe:

``` r
install.packages(
  "sitemapr",
  repos = c("https://bart-turczynski.r-universe.dev", "https://cloud.r-project.org")
)
```

Or install the development version from GitLab:

``` r
# install.packages("pak")
pak::pak("gitlab::bart-turczynski/sitemapr")
```

Its URL-parsing dependency,
[rurl](https://CRAN.R-project.org/package=rurl), is installed
automatically from CRAN.

## Usage

### Read a sitemap into a tidy tibble

`read_sitemap()` accepts a sitemap URL or a local file (`.xml`, `.txt`,
`.gz`, or `.tar.gz`) and returns one row per URL, with `lastmod`,
`changefreq`, `priority`, and the image/video/news/alternate extension
columns.

``` r
library(sitemapr)

sitemap <- '<?xml version="1.0" encoding="UTF-8"?>
<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
  <url>
    <loc>https://example.com/</loc>
    <lastmod>2024-01-01</lastmod>
    <priority>1.0</priority>
  </url>
  <url>
    <loc>https://example.com/?page=about</loc>
    <changefreq>monthly</changefreq>
  </url>
</urlset>'

path <- tempfile(fileext = ".xml")
writeLines(sitemap, path)

read_sitemap(path)
#> # A tibble: 2 × 9
#>   loc    lastmod             changefreq priority images video  news   alternates
#>   <chr>  <dttm>              <chr>         <dbl> <list> <list> <list> <list>    
#> 1 https… 2024-01-01 00:00:00 <NA>              1 <NULL> <NULL> <NULL> <NULL>    
#> 2 https… NA                  monthly          NA <NULL> <NULL> <NULL> <NULL>    
#> # ℹ 1 more variable: source_sitemap <chr>
```

A top-level sitemap index is expanded recursively (cycle-safe, depth-
and count-capped) so every reachable child sitemap’s rows carry
provenance.

### Validate against the schema and protocol

`validate_sitemap()` returns a stable findings tibble: a row for each
problem, with a `code`, a `severity`, and the `layer` that produced it,
such as `schema`, `protocol` or `fetch`. Of a code with more than 100
findings, one row counts the rest. The same source and mode always yield
a row-for-row identical result.

``` r
invalid <- '<?xml version="1.0" encoding="UTF-8"?>
<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
  <url><loc>https://example.com/</loc><priority>2.0</priority></url>
  <url><loc>/relative/path</loc></url>
</urlset>'

path <- tempfile(fileext = ".xml")
writeLines(invalid, path)

findings <- validate_sitemap(path)
findings[, c("code", "severity", "layer")]
#> # A tibble: 3 × 3
#>   code                           severity layer   
#>   <chr>                          <chr>    <chr>   
#> 1 SCHEMA_INVALID                 info     schema  
#> 2 PROTOCOL_URL_NOT_ABSOLUTE      error    protocol
#> 3 PROTOCOL_PRIORITY_OUT_OF_RANGE info     protocol
```

An `error` means that something listed won’t be used, a `warning` that a
rule is broken or a hint is lost. Pass `mode = "non-strict"` to drop
strict-only findings.

### Discover a site’s sitemaps

`discover_sitemaps()` takes a site-root URL, reads the `Sitemap:` lines
of its robots.txt, tries some common sitemap paths (generic, then
WordPress/Shopify), and returns a discovery tree: one row per candidate,
marked `accepted` or `rejected`. It needs network access, so it is not
run here.

``` r
discover_sitemaps("https://example.com")
```

### Audit in one pass, and make a report

`audit_sitemap()` reads a source once and returns its URLs and its
findings together. It can add the rules of Google, Bing and Yandex, and
a robots.txt check. `report_sitemap()` makes an HTML report of it.

``` r
audit <- audit_sitemap(path, checks = c("google", "yandex"))
audit_findings(audit)[, c("code", "severity", "rulesets")]
#> # A tibble: 5 × 3
#>   code                           severity rulesets                    
#>   <chr>                          <chr>    <chr>                       
#> 1 SCHEMA_INVALID                 warning  yandex                      
#> 2 SCHEMA_INVALID                 info     sitemaps.org, google        
#> 3 PROTOCOL_URL_NOT_ABSOLUTE      error    sitemaps.org, google, yandex
#> 4 PROTOCOL_PRIORITY_OUT_OF_RANGE warning  yandex                      
#> 5 PROTOCOL_PRIORITY_OUT_OF_RANGE info     sitemaps.org, google
```

## Learn more

- Full reference and articles:
  <https://bart-turczynski.gitlab.io/sitemapr/>
- Getting-started vignette:
  `vignette("introduction", package = "sitemapr")`
