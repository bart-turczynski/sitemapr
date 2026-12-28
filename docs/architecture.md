# Architecture

This document captures durable project context, constraints, and design
decisions. See `docs/decisions/` for individual ADRs.

---

## 1. Product position

`sitemapr` is a **library**, not a web application. It ports the deterministic
parsing and validation engine from the TypeScript `sitemap-validator` reference
into a CRAN-publishable R package. All product infrastructure (report pages,
database, queue/worker, object storage, public submission API, Java schema
service) stays out of scope.

---

## 2. Standards baseline

| Standard | Role in `sitemapr` |
|---|---|
| Sitemap Protocol 0.9 (`sitemaps.org`) | Core XML/text/index rules |
| W3C XML 1.0, XML Namespaces, XML Schema 1.0 | XML/schema/date behavior |
| W3C Date-Time profile | `lastmod` values |
| RFC 822 | `pubDate` values in RSS feeds |
| RFC 3986 / RFC 3987 | URI/IRI parsing, normalization, IRI→URI mapping |
| Google image/video/news/hreflang docs | Extension semantics |

WHATWG URL behavior may guide parser edge cases where web reality diverges, but
any conflict with the sitemap.org/RFC baseline is an explicit product decision.
One such decision: `<loc>` identity follows the WHATWG URL standard, with
RFC 3986 percent-triplet normalization on top (ADR-005 amendment); encoding
conformance still follows RFC 3986/3987.

Beyond this baseline and Google's extension semantics, **per-engine sitemap
validation** (opt-in `sitemaps.org` / `google` / `bing` / `yandex` rulesets) is
governed by `docs/decisions/ADR-009-per-engine-validation-profiles.md` and
`docs/sitemap-spec.md` §12. Those rules are additive and opt-in; the baseline in
this table is what a default validation applies.

---

## 3. Layer model (A–F)

```
A  source access        fetch + redirect + SSRF guard
B  format classification  byte-level sniff (not Content-Type or extension)
C  XSD schema           xml2::xml_validate against bundled profiles (XSD 1.0)
D  protocol/semantic    R checks for rules XSD cannot express
E  per-URL page         HTTP status, canonical, robots meta  [post-v1]
F  findings assembly    collect, de-dup, sort; not itself a pass/fail
```

v1 implements layers **A, B, C, D, and F**. Layer E is deferred.

Errors produced by A/B (parse APIs) are classed conditions, never findings
tibble rows. Only `validate_sitemap()` and `audit_sitemap()` populate the
findings tibble (F).

### One path for read, validate and audit

`read_sitemap()`, `validate_sitemap()` and `audit_sitemap()` take the same two
steps (`R/resolve-source.R`), so each source is fetched and parsed once per
call:

1. `open_source()` fetches the source or reads the file, inflates it, and
   decodes the document or extracts the archive. A root audit hands in the
   response that discovery fetched (ADR-012 §2).
2. `expand_source()` fetches the children of an index, wherever the index came
   from, unless the call is offline (ADR-015).

One exception: when a DTD hides the root element from the sniffer, it parses the
document as well, to name the format.

Two projections of the result follow. `source_rows()` (`R/read-sitemap.R`) makes
the rows and problems, `source_findings()` (`R/validate-sitemap.R`) the
findings. A read wants the first, a validation the second and an audit both. A
projection fetches no sitemap and leaves the source as it was. A streamed audit
takes the rows of each leaf as they land (`leaf_consumer()` in
`R/audit-pipeline.R`): it delivers and checks them there, and keeps none.

A run can apply several rulesets (`R/ruleset-views.R`). Each check runs once. The
few that depend on the rules mark their findings with the rulesets they are for,
and `source_views()` then assembles one findings table per ruleset, a view. A
validation runs one ruleset and returns its view. An audit joins its views into
one table with a row per problem and keeps the views beside it
(`R/audit-rulesets.R`). The report shows that table, a comparison of the checks
on which the rulesets differ, and the verdicts under each
(`R/report-rulesets.R`). It counts a problem once, also where an engine's own
level gives it a second row (`findings_counted()`).

`source_run()` says what a call wants, and a new option goes there: whether it
wants rows, which checks (mode, rulesets, robots, page inspection), where
streamed rows go, and whether it is offline. It also checks the call's `limits`, `index_limits` and
`policy`, so that a bad one ends the call before its first source.

### What a call recovers from

`R/source-failures.R` lists the condition classes that mean a source failed. For
one submitted source a read and a validation raise them. Several sources and an
audit record them as a problem and a finding, and a failed index child is an
outcome of its index (ADR-008 §4). Any other error is a bug: it ends the call as
`sitemapr_internal_error`, with the phase and the source, and no partial result.
So a new way to fail needs a class in that table, given where the operation
fails. A test compares the table with the classes the package raises.

---

## 4. v1 vertical slices (module map)

Each slice corresponds to a tracer-bullet issue in the issue tracker.

| Slice | Entry → Exit | Key components |
|---|---|---|
| Input normalization | User call → source records | Entrypoint policy, `rurl`, provenance |
| Discovery | Site root → accepted/rejected candidates | Guess catalog, `ssrfr`, `discover_sitemaps()` |
| Fetch & classification | Source record → classified byte stream | `ssrfr` (SSRF guard and transport), byte-level sniffer |
| Decode | Byte stream → decoded document, or why it could not be read | `R/decode.R`, the one decoder for every route; XML/text/feed parsers, `xml2` |
| Index expansion | `sitemapindex` → expanded children | Recursion, cycle detection, depth/count caps |
| Schema validation (Layer C) | Parsed doc → schema findings | Bundled XSD profiles, runtime-generated mixed profiles |
| Protocol validation (Layer D) | Parsed doc → protocol findings | Counts, field rules, URL scoping, hreflang policy, encoding |
| Findings assembly (Layer F) | Per-source findings → final tibble | `validate_sitemap()` output contract |

### Protocol rule owners

Each name below pairs `R/<name>.R` with `tests/testthat/test-<name>.R`.
`validate_protocol()` in `protocol-validate` orders the rule families and
includes source diagnostics from `classification-validate`. Its tests pin
the combined order before Layer F sorts findings.

| Name | Responsibility |
|---|---|
| `findings-build` | The one builder of producer findings, for every layer |
| `protocol-findings` | Entry and document findings, and subject references |
| `protocol-fields` | Counts, size, field values, tag limits and lastmod patterns |
| `protocol-url-facts` | URL components, port recovery and first occurrences shared across formats |
| `protocol-scope` | Directory and authority policy for page URLs |
| `protocol-loc` | Entry URL findings, escaping, length and duplicates |
| `protocol-text` | Line numbers, blank lines, URL checks and counts for text inputs |
| `protocol-index` | Child lastmod checks and child references for reused loc rules |
| `protocol-extensions` | Image, video and news fields and limits |
| `hreflang-attrs` | Raw link attributes shared by protocol, graph and page checks |
| `protocol-hreflang` | Token and link rules within an entry |
| `hreflang-graph`, `hreflang-findings` | Relationships across entries and their findings |

---

## 5. URL-stack contract

`sitemapr` and `rurl` have a clear division of labor:

| Concern | Owner |
|---|---|
| Parse URL into components | `rurl::safe_parse_urls()` |
| IDNA host normalization | `rurl` (via `punycoder`) |
| WHATWG parse and dot-segment resolution (`url_standard = "whatwg"`, pinned) | `rurl` |
| Malformed-escape case in the path (ADR-005 amendment; `sitemapr`'s triplet normalization still decodes a valid triplet that directly follows one, a known gap) | `rurl`, then `sitemapr` |
| Percent-triplet normalization (path, query), default port, malformed-escape case in the query and redirect targets (ADR-005 amendment) | `sitemapr` |
| Userinfo escapes in the key (not pinned; ADR-005 amendment, known gaps) | `rurl` (installed version) |
| IP-host detection | `rurl` |
| Public suffix / registered domain | `rurl` (via `pslr`) |
| Sitemap entrypoint policy (bare domain → `https://`) | `sitemapr` |
| Guard for outbound requests, and the reason code of a refusal | `ssrfr`, also for robotstxtr's requests |
| `loc` full-URL identity key (for dedup, scoping) | `sitemapr` (assembled from `rurl` components; not `rurl::clean_url`) |
| Sitemap protocol URL rules (absolute http/https, host present, scoping) | `sitemapr` Layer D |

`rurl::clean_url` is **not** used as the `loc` identity key (or as the fetch
URL): it is a display helper that drops port, query, fragment, and userinfo,
several of which are meaningful for sitemap duplicate detection and fetch URL
assembly. `sitemapr` builds its own canonical form from the `rurl` component
set, and the same string serves as both the fetch target and the identity key
(SITE-vrgszbnu), except that results never show the login of an address, which
is refused (#145): user name, host, path, and **query** are kept (a dynamic
endpoint or a paginated `sitemapindex` child such as `?page=2` is a distinct
resource); the scheme's **default port** (`:80`/`:443`) is collapsed so it is
identity-equivalent to no port; and the **fragment** is dropped, since it is
never sent over HTTP and identifies no separate fetched resource (RFC 3986
§3.5). Tracking-parameter stripping is deliberately not attempted — the server
is the authority for what a query means.

The canonical form is a **comparison key and a `resolves-to` hint, never a
replacement** for the user's URL: `read_sitemap()` and every finding's
`subject_ref` carry the original `<loc>` bytes (ADR-004 posture). Validation
reports the *delta* between raw and canonical — it does not rewrite the sitemap
(ADR-005). That delta drives two checks: `<loc>` equivalence (a sitemapr lint —
byte-identical → `PROTOCOL_DUPLICATE_LOC`; canonical-equal but raw differs →
`PROTOCOL_URL_EQUIVALENT`; both `info`) and URL encoding conformance
(`PROTOCOL_URL_NOT_ESCAPED`, per RFC-3986/3987).

**`rurl` is invoked only where it can change the answer** (ADR-005). A raw
`<loc>` that is pure ASCII with no `%` and no character RFC-3986 would
percent-encode is already canonical; its key is built from a cheap `curl`-level
parse, skipping `rurl`'s ~70×-costlier per-URL IDNA/PSL/IRI machinery. `rurl`
runs for URLs with a byte ≥ 0x80, a `%`, or an escape-triggering ASCII char.
The fast path is taken **only where `rurl` is provably a no-op**, so the result
is byte-identical to running `rurl` on every URL.

`pslr` and `punycoder` are normally indirect dependencies (through `rurl`).
They are imported directly only if an implementation need arises for raw Public
Suffix List or Punycode/IDNA operations outside a full URL parse.

---

## 6. Schema design (Layer C)

Bundled schemas live in `inst/schemas/` (read-only after install — never written
at runtime). A document with extensions is validated against a small wrapper XSD
made for its namespaces. The wrapper is never written to a file. It names the
bundled schemas by their **file names**, and libxml2 loads them with
`inst/schemas/` as the working directory, which the session gets back at once
(`in_folder()` in `R/schema-profile.R`). A path in the wrapper would be read as
a URI, and libxml2 versions differ in which form of one opens a folder with a
space, an accent or a `%` (#157). Schema files that cannot be loaded are an
internal error, never a finding about the sitemap.

All schema parsing uses **XSD 1.0** via `xml2::xml_validate()` / libxml2.
XSD 1.1 is explicitly out of scope (ADR-001). Rules that exceed XSD 1.0's
expressive power are implemented in Layer D.

XXE safety: `xml2::read_xml()` does not expand external entities without
`NOENT`/`DTDLOAD`. These options are never passed in `sitemapr` code. Neither is
`HUGE`, so libxml2 refuses a document whose internal entities multiply. Within
that limit, the text of an internal entity and what it adds to an extension
element read as if written out (`R/parse-entities.R`).

An element that an entity puts directly under the root or in an entry is not
read. The read has a problem for it, and every check it matters to records it
as missed, so none passes in full (#103). Such an entry is not reported as one
without a `<loc>`, unless its entity surely holds none. The same goes for what
else may be missing or differ because of it: a self-reference, a return link,
an `x-default`, or a date that is not the same as the rest (#114). An entity with
whole entries in it may hold any of these, whatever is in them.

---

## 7. Output contracts

Every exported function, its arguments and the one meaning of each name are in
[exported-surface.md](../tests/testthat/exported-surface.md), which a test
compares with the package.

### `read_sitemap()` → tidy tibble

Columns: `loc`, `lastmod` (POSIXct; the `pubDate` of an RSS item), `changefreq`, `priority`,
`images` (list-column), `video` (list-column), `news` (list-column),
`alternates` (list-column), `source_sitemap`.

This typed tibble is a **projection** for callers, not the input to validation.
The typed/coerced columns (`lastmod` → POSIXct, `priority` → numeric) are lossy
in dimensions some Layer D field rules must inspect, so validation consumes a
faithful, string-preserving parse instead — mirroring Layer C, which validates
the raw doc. See ADR-004.

`source_sitemap` provenance values (v1): `submitted-directly`,
`submitted-list`, `guessed-path`, `child-of-index`, `extracted-archive`.

### `discover_sitemaps()` → discovery/index structure

Columns: `depth`, `parent_sitemap`, `sitemap_url`, `page_count`, `gzip`,
`status`, `reason`, `reason_code`, `provenance`. `reason_code` is `ssrfr`'s code
for a refused request or an address that cannot be read, `NA` for any other row.

Includes accepted and rejected discovery candidates as well as expanded index
children.

`provenance` column values: `guessed-path` (a `from = "root"` catalog
candidate), `robots` (a `Sitemap:` directive from robots.txt; ADR-006), `seed`
(a `from = "sitemap"` exact-URL root or a `discover_sitemaps_from_bytes()` root), and
`child-of-index` (a node reached by recursive sitemapindex expansion).

Both provenance vocabularies above — `read_sitemap()`'s `source_sitemap` and
this `discover_sitemaps()` `provenance` column — are reconciled with ADR-009's
independent **`discovery_provenance`** axis as one explicit crosswalk (the
mapping of record is `docs/sitemap-spec.md` §12.1):

| `discovery_provenance` | `source_sitemap` (`read_sitemap()`) | `discover_sitemaps()` `provenance` |
|---|---|---|
| `supplied` | `submitted-directly` / `submitted-list` | `seed` |
| `robots_txt_reference` | — | `robots` |
| `guessed_path` | `guessed-path` | `guessed-path` |
| `index_child` | `child-of-index` | `child-of-index` |
| `archive_derived` | `extracted-archive` | — |
| `organic` | — | — |

The ruleset-aware `validate_sitemap()` surface now threads this axis, together
with the structured `authority_evidence`, through the per-source validation
context (`ruleset_context()`). The context given for an index holds for the
sitemaps it lists, as Google documents; a child inherits nothing else.
`ruleset_context_child()` builds the context of one that is checked alone, and
takes no parent context (ADR-009 §1; §12.1). A robots.txt reference used
as cross-site *trust* (`authority_evidence = target_host_robots_reference`) is
distinct from robots.txt *discovery* (`discovery_provenance = robots_txt_reference`
≈ the `robots` provenance value).

### Comparing findings and settings

`compare_sitemap_audits()` matches findings by `code`, subject and `evidence`,
and counts equal ones. The columns that record settings never make a finding new
or changed. `settings` in the result has the settings of both audits, read from
the run manifest, and `print()` shows those that differ (ADR-014 §10).

Audits made with the same engines are compared by the tables they show, where
`rulesets` counts like the severity. Of audits made with different `checks`, only
the findings under the rulesets both used are compared
(`audit_diff_findings()`). Each of these is compared on its own view, and
the differences are then joined into rows with `rulesets`. The joined tables
themselves cannot be compared, since the cap per code may leave out a row in one
of them because of an engine that the other did not use.

An audit does not always have all rows: the cap cuts the findings of a code, and
a streamed audit keeps no URLs. The run then records how many rows there were and
a digest of them (`R/row-digests.R`), per code in the run manifest (`cut`) and
per sitemap in the attribute `streamed_sitemaps` of the empty `urls` table. A
digest is the sum of the hashes of the rows. So it does not depend on their order,
and what a comparison lists can be taken away from it to see whether that is all.

In a code that was cut, a row counts as added or removed only if the other audit
would have kept it too, had it found it: it sorts before the last row that the
other table has. Everything else that the digests show is in `unlisted`, by code
or sitemap and with both numbers. Without a digest, as in an audit put together
by hand, `unlisted$changed` is `NA` and `audit_unchanged()` is `FALSE`: it is
`TRUE` only for audits known to be equal. `REPORT_TRUNCATED` is not compared.

Rows with the same key are counted in every component, so one of two equal
entries that is gone is a change.

### Interpreting missing URLs in an audit comparison

The default comparison reports differences in the five audit components.
To distinguish a missing observation from a confirmed absence, compare
two saved captures with the same scope. Save each one with
`audit_sitemap(x, coverage = TRUE)` to retain location counts and discovery
evidence from that run. The default capture omits this extra attribute.

```r
d <- compare_sitemap_audits(old, new, coverage = TRUE)
d$coverage
d$missing_urls
```

`coverage` reports each capture's state and whether the two are comparable.
Confirmation requires both captures to have matching source lineage, successful
fetches, source checks and retained row counts that agree with the tree.
This covers XML URL sets in a single level of index expansion or discovery.
Each entry must have exactly one core location. Discovery at the candidate
ceiling leaves coverage incomplete because further candidates may be missing.
A directly submitted leaf has no independent count. A text child can lose
undecodable lines, and gzip metadata hides the inner format. Such evidence is
insufficient, as are legacy audits without source checks. A failed sibling,
traversal cap, streamed result or ambiguous redirect prevents confirmation
across the capture.

`missing_urls` counts exact locations per source. Only `confirmed_absent`
means no copy remains in the compared sitemaps. `absent_from_source` means a
copy remains elsewhere, and `fewer_occurrences` means the same source still
lists the URL. Treat `unobserved` as inconclusive. The comparison makes no
claim about page availability. Neither extra table affects `summary()` or
`audit_unchanged()`, which still describe the component differences.

### Zeros that are not known

An empty table does not say why it is empty. `R/run-known.R` answers for the
report, `print()` and `summary()`, from the run manifest:

- **Findings.** None is a result only if the evidence has a check that ran and
  the table is unchanged. Otherwise the head says "Errors not known" with the
  reason, and `summary()` gives `NA`. Rows without evidence speak for themselves
  alone: "No errors in these findings". The counts include what the cap left out.
- **URLs.** A streamed audit has its number in `streamed_row_count`. Zero is a
  result only if no source missed the stage that counts entries.
- **Sitemaps.** One that stopped before its root element was read, or whose URLs
  were left out whole, is "not read". It has a row with the reason, also if no
  server answered and there is no source record, and is not in the count of
  sitemaps. Without evidence, as with `read_sitemap()` alone, the problems and
  the HTTP status tell.

`report_sitemap()` reads nothing once it is given `audit`, `urls` or `findings`.
What was not given is not known. The folder tree is a table of nodes, built and
written level by level (`R/report-tree.R`), so no address can exhaust the stack.

### `validate_sitemap()` → findings tibble

See `docs/findings-contract.md` for the full column contract. A default call
returns the stable ten-column schema; an opt-in per-engine ruleset call adds
versioned, additive `ruleset` / `ruleset_revision` / `context` / `provenance`
fields through a separate engine-aware surface, never by widening the pinned
table (ADR-009 §5/§6).

---

## 8. Dependency rationale

| Package | Role | Minimum version |
|---|---|---|
| `xml2` | XML parsing + XSD validation (libxml2) | TBD in M0 |
| `ssrfr` | Guarded fetching, one hop or a batch of hops at a time (ADR-013); sitemapr keeps redirects, retry/backoff, throttling | ≥ 1.1.0 |
| `rurl` | URL engine (parsing, normalization, IP detection, PSL) | 1.4.0 |
| `pslr` | Public suffix list (normally indirect via `rurl`) | ≥ 1.0.2 |
| `punycoder` | Punycode/IDNA (normally indirect via `rurl`) | ≥ 1.2.0 |
| base R | `gzfile()`/`gzcon()`, `untar()` | — |

No system Java, no `JAVA_HOME`, no subprocess, no `SystemRequirements` beyond
what `xml2` already declares.

---

## 9. Archive safety (local `.tar.gz`)

Extraction limits (configurable):

| Limit | Default |
|---|---|
| Max archive size on-disk | 50 MB |
| Max file count per archive | 100 |
| Max total decompressed size | 200 MB |

Additional rules:
- Skip directories and special entries.
- Read a member under its full path when a GNU or PAX header holds one, and
  apply the checks below to that path. The path may take 4,096 bytes and all
  such headers together 4 MiB; longer or invalid ones make the archive
  malformed.
- Put a sparse `.xml` or `.txt` member (`tar --sparse`, GNU or PAX) back
  together under its real name. Its holes count toward the decompressed size
  before they are allocated, and the sparse maps outside a PAX header may
  together take 4 MiB. A member past either bound, or with an invalid or
  unsupported map, is reported and skipped. Other sparse members are skipped for their name.
- Reject path-traversal components (e.g., `../`).
- Skip non-sitemap files with an `info`-severity finding.
- Support inner `.gz` within the archive, and read a `.xml.gz` or `.txt.gz`
  member that is not compressed as what it is. A corrupt inner stream is
  reported and skipped, and the other members are read. One that inflates past
  the decompressed size limit ends the read of the archive, corrupt or not: it
  may be a bomb.
- Check each sitemap on its own: limits, duplicates and dates never look across
  members.
- Handle empty or malformed tars with a typed error finding.

---

## 10. CRAN constraints

- All tests run offline; no network calls in `R CMD check`.
- No `SystemRequirements` beyond what `xml2` already declares.
- Bundled assets in `inst/` (schemas, fixtures) carry license/provenance
  files before submission (a `R CMD check` / CRAN-policy blocker without them).
- Memory: per-file discipline; never materialize the full expanded index tree.
  A spec-legal 50 MB file must be DOM-parseable in full for `xml_validate`.
