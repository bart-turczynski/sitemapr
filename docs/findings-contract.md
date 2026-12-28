# Findings contract

This document defines `validate_sitemap()`'s output tibble as a
**compatibility contract**. Column names, layer vocabulary, `subject_ref`
format, and finding codes are stable across releases. Adding a new column or
a new code value is a documented addition. Removing or renaming any of the
above is a documented breaking change.

The **machine-readable catalog of every finding code** — its canonical name,
default severity, layer, subject type, strict-only flag, ruleset applicability,
and the `sitemap-validator` alias it reconciles with — lives in
[`findings-registry.csv`](findings-registry.csv). That CSV is the single
source of truth shared with the sibling TypeScript implementation
(`sitemap-validator`); this document is the prose contract that explains it.
When the two disagree, the CSV wins for code metadata and this document wins
for structure and semantics.

The registry is committed **twice**, byte-identically. `docs/findings-registry.csv`
is the canonical, cross-port copy — the one the sibling reads and the one to edit.
`inst/findings-registry.csv` is a shipped duplicate: `docs/` is `.Rbuildignore`d,
so an *installed* sitemapr cannot read the canonical copy, and run-time code needs
one (see the `status` semantics below). The package reads only the `inst/` copy,
through `system.file()`. `tools/check-findings-registry.R` asserts the two files
are byte-identical, so **editing a registry row means copying the `docs/` file over
the `inst/` one** or the check fails.

---

## Output tibble columns

| Column | Type | Description |
|---|---|---|
| `code` | `character` | Machine-readable finding code (see `findings-registry.csv`). Stable across releases; changes are breaking. |
| `severity` | `character` | `"fatal"` / `"error"` / `"warning"` / `"info"` (see [Severity levels](#severity-levels)) |
| `layer` | `character` | Which processing layer produced this finding (see layer vocabulary). |
| `subject_type` | `character` | What the finding refers to (`"document"`, `"entry"`, `"field"`, `"index-child"`, `"archive-member"`, `"page-url"`, `"source"`, `"report"`). |
| `subject_ref` | `character` | Stable reference within the subject (e.g. `"https://example.com/sitemap.xml"`, `"https://…#entry:42"`, `"https://…#field:loc"`). Never a raw integer offset; always anchored to a stable identifier. |
| `message` | `character` | Human-readable description of the finding. Suitable for display; may change across patch releases. An address that a sitemap, a robots.txt or a page gives can be quoted as it stands there, a login in it included, except that control characters and marks of bidirectional text are percent-encoded. |
| `evidence` | `list` | Named list: `excerpt` (character ≤ 500 chars; ≤ 200 chars for text-sitemap lines), `line` (integer or `NA`), `column` (integer or `NA`). Always a normalized snippet, never raw parser output. A finding about a request that was refused, or about an address that cannot be read, has a fourth field, `reason_code` (character): `ssrfr`'s code, such as `private` or `downgrade` ([Refused requests](#refused-requests)). Other findings do not have it. |
| `mode` | `character` | The mode under which the finding was produced: `"strict"` or `"non-strict"`. |
| `is_strict_only` | `logical` | `TRUE` if the rule only fires in `strict` mode and is suppressed in `non-strict`. |
| `remediation_hint` | `character` | Optional. A short actionable suggestion, as for every refused request. `NA` when not applicable. |

These ten columns are the **stable, legacy-compatible contract** (schema v1). A
default or baseline (`sitemap_ruleset = "sitemaps.org"`) `validate_sitemap()` call
returns exactly this shape, unchanged. The opt-in per-engine ruleset surface adds
**additive** fields (`ruleset`, `ruleset_revision`, `context`, `provenance`) under
a versioned, engine-aware entry point — never by silently widening this pinned
table. See [Per-engine ruleset extension (ADR-009)](#per-engine-ruleset-extension-adr-009).

---

## Layer vocabulary

The `layer` column is constrained to this fixed set:

| Value | What it covers |
|---|---|
| `"input"` | Entrypoint normalization; format of the user-supplied argument |
| `"fetch"` | Network request, redirect chain, SSRF guard, timeout, body limit |
| `"discovery"` | Candidate discovery from a site root: robots.txt `Sitemap:` declarations and guessed paths |
| `"classification"` | Byte-level format sniffing and encoding checks |
| `"decompression"` | Gzip / archive extraction |
| `"schema"` | XSD Layer C validation |
| `"protocol"` | Protocol/semantic Layer D checks |
| `"index-expansion"` | Sitemap index recursion, cycle detection, depth/count caps |
| `"page"` | Per-URL live page inspection (Layer E) |
| `"robots"` | robots.txt allow/disallow testing (Layer E) |
| `"report"` | Finding assembly, dedup, cross-source aggregation |

Both Layer E layers ship and both are **opt-in**, so both stay empty on a default
call. `"robots"` is emitted by `validate_sitemap(check_robots = TRUE)` and
`audit_sitemap(checks = "robots")`, `"page"` by
`validate_sitemap(inspect_pages = TRUE)`. Encoding findings
(`ENCODING_*`) are emitted under `"classification"`, not a separate encoding
layer.

---

## Subject ref format

A `subject_ref` names the document a finding is about, optionally followed by a
fragment naming something inside it:

```
<sitemap-url>[#<kind>:<payload>]
```

Three rules govern the whole grammar. They apply to **every** fragment kind, not
case by case:

1. **The base keeps the document's actual scheme.** `https://example.com/s.xml`
   stays `https://`; an `http://` document stays `http://`. A local filesystem
   path has no scheme and is used verbatim — deliberately not dressed up as
   `file://`, since a relative path has no correct authority form and an absolute
   one would make the ref machine-dependent. Local input is not part of the
   cross-port join.
2. **Every payload that is a URL or a path is percent-encoded**, over its UTF-8
   bytes, keeping only the RFC 3986 §2.3 unreserved set (`A-Z a-z 0-9 - . _ ~`),
   uppercase hex per §2.1. The encoding is applied even where it is a no-op (an
   XML element name) so the rule has one definition and no emitter has to judge
   whether its payload "needs" it.
3. **Every ordinal is one-based**, counting position within the document named by
   the base.

Rule 2 is what makes a ref *parseable*. A `<loc>` may itself contain `#`, `:`, or
`/`, so an unencoded child URL inside a fragment left `(base, kind, payload)`
ambiguous. After encoding, no payload contains a delimiter the grammar uses, so
splitting on the first `#` and then the first `:` is exact. A ref to something
inside an archive member has two fragments. Everything before the last one is
the member's own ref, which is the base of what is in the member.

Fragments (present when the finding is scoped below document level):

| Fragment | Meaning |
|---|---|
| `#entry:<n>` | The nth URL entry within the document |
| `#field:<name>` | A specific element or attribute name within an entry |
| `#index-child:<n>:<url>` | The nth child `<loc>` in a `sitemapindex`, and which child it is |
| `#archive-member:<path>` | A file path within a `.tar.gz` archive. It names a document, so one more fragment can follow it: `x.tar.gz#archive-member:a.xml#entry:5` is the fifth entry of that member |
| `#line:<n>` | A specific line in a text sitemap |
| `#page-url:<url>` | An advertised page URL being tested (the `page-url` subject) |
| `#report:<scope>` | A run-level event scoped to the whole call, not to anything inside the document (the `report` subject) |

`#index-child` carries **both** an ordinal and the child URL. The URL alone
cannot address a duplicate occurrence: an index that lists the same `<loc>` twice
draws two findings, and without the ordinal both would carry one ref. The URL is
kept alongside it because an ordinal alone is unreadable.

Its ordinal renders as `-` when the child's position in the base document is not
established. That is a real state, not a placeholder for laziness: index
expansion records a child that may sit arbitrarily deep *below* the
traversal root, so its position *in the root document* does not exist. A
fixed-arity `-` says so, rather than emitting a shorter ref a parser would have
to guess at.

A `report`-subject finding still anchors to the traversal root so the run is
identifiable, but takes a `#report:<scope>` fragment rather than pointing at a
document member. The aggregate traversal budgets
(`INDEX_TOTAL_SITEMAPS_EXCEEDED` / `INDEX_TOTAL_URLS_EXCEEDED`) use
`#report:traversal-budget`, and the notice of an offline call
(`INDEX_CHILDREN_NOT_READ`) uses `#report:offline`. The notice of a held-back
header (`FETCH_HEADER_HELD_BACK`) is about a site, not about one of the call's
sitemaps, so it anchors to that site: `https://cdn.example.com#report:held-back-headers`.
So does `ROBOTS_HEADER_HELD_BACK`, with `#report:robots-headers`.
Anchoring a run-level event to whichever child was
in hand when a budget ran out would read as an accusation against a document
that is not at fault; the child URL is carried as `evidence` instead.

The `page`/`robots` layers use the `page-url` subject to scope a finding to one
advertised page URL. Its `subject_ref` anchors to the sitemap that advertised
the URL and names the page in the fragment:
`<sitemap-url>#page-url:<encoded-url>`. Both layers emit it. The one exception
in the family is `ROBOTS_SITEMAP_DISALLOWED`, which is about the sitemap document
rather than a URL it lists and therefore takes the `source` subject.

---

## Severity levels

A level says what is lost, not how bad the mistake looks (#80):

| Level | Meaning |
|---|---|
| `fatal` | We couldn't read the source at all |
| `error` | Something listed won't be used: a page, a child sitemap, an image, video or news entry, or a language link |
| `warning` | Everything listed is still used, but a rule is broken or a hint is lost |
| `info` | Worth knowing, nothing is lost |

1. Behavior outranks labels: first what we observed, then what an engine says it
   does. What it calls the problem doesn't count. No evidence of loss means
   `warning`.
2. Each code has one general level, based on what most engines with known
   behavior do. On a tie the more serious level wins.
3. An engine gets its own level only when its known behavior differs. An engine
   that says nothing takes the general level. If none says anything, the level is
   `warning`.
4. A schema error about a bad `lastmod`, `changefreq` or `priority` value takes
   that tag's level.

`findings-registry.csv` records the general level. The exceptions are:

- **`FETCH_REDIRECT_LIMIT`** is an `error` even where the sitemap was not
  reached, so a source we could not read is not always `fatal`. The address is
  the same mistake either way: Google does not follow it to the end.
- **Yandex and `priority`.** Google and Bing ignore the tag, so
  `PROTOCOL_PRIORITY_OUT_OF_RANGE` is `info`. Yandex orders its crawl by it, so
  there it is a `warning`, and so is a schema finding on that tag.
- **Yandex and `noindex`.** Yandex lets an explicit `index` or `all` override a
  `noindex`. Where that keeps the page indexable, the two `PAGE_*_NOINDEX` codes
  are a `warning` instead of an `error`.
- **`SCHEMA_INVALID`** is a `warning`: it shows a broken rule, and a loss is
  possible, but this finding alone does not show one. A bad `changefreq` or
  `priority` value is `info` (rule 4). The two are told apart by how the
  parser's error starts, since its text is all R gets: a value error quotes the
  value or names a facet right after the element name. The message then begins
  "The value of element". A tag in the wrong order or given twice is structure,
  so a `warning`. It also stays a `warning` where a protocol finding on the same
  entry is an `error`, as for `<loc>abc</loc>`: that finding shows the loss.
- **`PROTOCOL_VIDEO_FIELD_INVALID`** is an `error` for a required field and a
  `warning` for an optional one, where only a hint is lost. Of `content_loc` and
  `player_loc` one is required, so a bad address in one is a `warning` where the
  other is usable. The page's own address in either is a `warning` too: Google
  forbids it and doesn't say what follows.
- **`HREFLANG_FORMAT_INVALID`** is a `warning` for the regions `UK`, `EU` and
  `UN`: Google ["ignores that part of the
  annotation"](https://developers.google.com/search/docs/specialty/international/localized-versions),
  so the link still counts for its language.
- **`PROTOCOL_URL_NOT_ESCAPED`** is `info` for a valid IRI (see below).

Four levels rest on judgment rather than on a stated loss:

- `PROTOCOL_URL_INVALID_ESCAPE` is an `error`. Google queues only URLs that
  "could be parsed without errors", and Yandex lists an incorrect address as an
  error.
- `HREFLANG_NON_RECIPROCAL` is an `error` under every engine, Yandex included,
  whose pages contradict each other.
- `PROTOCOL_URL_OUT_OF_SCOPE` is a `warning`. The standard drops such URLs, but
  Google lifts the limits for sitemaps submitted through Search Console, which
  sitemapr can't see. Its `remediation_hint` says when the URL may be fine.
- The 50,000 URL and 50 MB limits are errors. No engine says what happens to the
  excess, but they publish them as hard limits.

The evidence for the engine rules is in `sitemap-spec.md` §12.9.

---

## Strict-vs-non-strict behavior

`mode` and `is_strict_only` together say which findings a mode adds or raises:

- **`mode`** records the mode the call was made in (`"strict"` or
  `"non-strict"`), not whether the rule *is* strict-only.
- **`is_strict_only = TRUE`** means the rule fires only in strict mode; under
  `non-strict`, no row is emitted for this code at all. Exactly three codes:
  `PROTOCOL_LASTMOD_DATE_ONLY`, `HREFLANG_HREF_RELATIVE`,
  `PROTOCOL_TEXT_BLANK_LINE`.
- **Strict elevation `info → warning`:** exactly one code is emitted at `info`
  but elevated to `warning` in strict mode (it still appears as `info` in
  non-strict): `ENCODING_BOM_DECLARATION_CONFLICT`.
- **Content-driven severity (not mode-driven):** `PROTOCOL_URL_NOT_ESCAPED` is
  `warning` when the raw `loc` contains a character illegal in both a URI and an
  IRI, and `info` when the raw `loc` is a valid IRI whose URI form is what
  crawlers fetch. The CSV records `warning` as its base.

`SCHEMA_INVALID` is emitted with `subject_type = "field"` for a located element
failure and `"document"` for a document-generic failure; the CSV records
`"field"` as its base. A nested index entry with a blank or missing `<loc>`
takes the subject type its own XSD check gives (see Schema codes).
`PROTOCOL_LOC_MISSING` has the base `"entry"`, and `"field"` in the cases
described under Protocol codes.

---

## Finding code taxonomy

Codes are namespaced by a layer-oriented prefix. The authoritative list — with
severity, layer, subject type, strict flag, sitemapr implementation status, and
the reconciling `sitemap-validator` code — is `findings-registry.csv`. The
prose below documents the semantics of the codes sitemapr emits. Codes carried
`validator-only` are not documented here; the registry row and the
[alignment section](#cross-implementation-alignment) cover them.

### Fetch codes (`FETCH_*`)
- `FETCH_FAILED` — the submitted source could not be fetched or read for a
  reason not covered by a more specific fetch code; in batched validation this
  lets other submitted sources continue. An index child with an absolute URL
  that fails to fetch (a non-2xx status, a transport failure, a URL `ssrfr`
  cannot parse) gets one too, on the child, and its siblings are still read;
  a sitemap that failed as both is one finding. A child that times out, exceeds
  the body ceiling or has too many redirects gets the specific code below
  instead. `fatal`.
- `FETCH_REDIRECT_LIMIT` — a submitted sitemap or an index child is behind more
  redirects than Google follows (10), or than `max_redirects` allows (default
  20). Between the two limits the sitemap is read and checked, and this comes on
  top. The message says which limit it was, and names a loop. `subject_ref` is
  the address that was asked for, as two of them can lead to one sitemap.
  `error`. (See ADR-003 §3.)
- `FETCH_SSRF_BLOCKED` — the fetch policy refused the source: the `ssrfr`
  guard refused an address, a scheme or an embedded credential, or an
  `https` to `http` redirect under `safety_level = "strict"`. The sitemap
  was not read, so this says nothing about its content. `evidence.reason_code`
  says why, and the message names the host and its address. `fatal`. (See
  ADR-013 §3 and [Refused requests](#refused-requests).)
- `FETCH_BODY_CEILING_EXCEEDED` — the per-resource safety ceiling (default
  500 MB of decompressed/effective bytes) was exceeded; the body is discarded
  and the source returns a partial result. An index child over the ceiling
  gets it on the child, as `FETCH_FAILED` above. `fatal`. (See ADR-003 §3.)
- `FETCH_TIMEOUT` — the request exceeded the wall-clock timeout (default 30 s);
  no usable body. An index child that times out gets it on the child, as
  `FETCH_FAILED` above. `fatal`.
- `FETCH_HEADER_HELD_BACK` — a header the caller set in `request_policy()` was
  not sent to a site it is not for, or to its own site after a redirect from
  another one, because `carry` does not name it. One
  finding for each header and site, however many requests went there, and only
  for a site that answered. `evidence.excerpt` is the header's name; its value
  is in no result. Credentials are not mentioned, as `carry` cannot send them.
  Not a fault of the sitemap, but a page or a sitemap that failed for want of
  the header is explained by it. `info`. (See ADR-003 §2.)

Scalar `read_sitemap()` / `validate_sitemap()` calls and parse APIs still
surface these as classed conditions where that was the historical behavior.
Batched `validate_sitemap()` / `validate_sitemaps()` calls emit the fetch
finding and continue with other submitted sources; batched `read_sitemap()` /
`read_sitemaps()` records the failed source in the `problems` attribute.

#### Refused requests

A refused request is reported as refused, with `ssrfr`'s reason code unchanged
(seor ADR 0016 §4). The code is in one field, `reason_code`, wherever a caller
reads results by program:

| Where | Field |
|---|---|
| `FETCH_SSRF_BLOCKED`, `PAGE_SSRF_BLOCKED`, `ROBOTS_INDETERMINATE` | `evidence$reason_code` |
| `discover_sitemaps()`, `audit_tree()` | column `reason_code`; `reason` is `blocked` |
| `sitemap_problems()` of a read, an audit or a tree | column `reason_code`; also for a robots.txt refused in the search for sitemaps |
| `probe_url()` | field `reason_code` |

The message names the refused host, which after a redirect is not the one the
caller gave, and for sitemapr's own requests its address. `parse` and
`malformed-address` are not refusals: the address cannot be read. They come with
`FETCH_FAILED`, `PAGE_FETCH_FAILED` or `ROBOTS_INDETERMINATE`, and with the
`reason` `unreachable` in a tree. robotstxtr's `https_downgrade` is shown as
`downgrade`.

An address with a login is refused, and neither its password nor its user name,
which can be a token, is shown: results have `https://redacted:@site.test/`. So
two refused addresses that differ only in their user name look the same. An
address that a sitemap or a robots.txt lists stays as it is there in a finding
about that entry, in `audit_urls()` and in a tree.

### Schema codes (`SCHEMA_*`)
- `SCHEMA_INVALID` — document fails XSD validation (Layer C). The XSD check
  runs on the submitted document only, never on a nested index reached through
  it, with one exception: for nested index entries whose `<loc>` is blank or
  missing, sitemapr reports the rows that the index's own XSD check gives
  and that the same check gives no longer once those entries are removed
  (same `subject_ref`, message and evidence), so submitting both gives one
  finding. The index's other faults are left to its own check, and nothing
  is added when that check stops at an unknown namespace either way.

  The message ends with the reason: a tag at the wrong place, a missing tag, a
  value that is too long, and so on. The words are sitemapr's own and quote
  neither the document nor libxml2 (`schema_error_words` in
  `R/schema-validate.R`). Where libxml2 says something that isn't known, the
  message has no reason. One tag with two different faults gives two findings,
  and so does a value that holds a tag instead of text: "holds tags" and "is
  empty". A fault that many entries share gives one, without a number.
- `SCHEMA_UNKNOWN_NAMESPACE` — namespace not recognized and not imported into
  the runtime-generated profile

### Protocol codes (`PROTOCOL_*`)
- `PROTOCOL_URL_COUNT_EXCEEDED` — more than 50 000 URL entries
- `PROTOCOL_SIZE_EXCEEDED` — sitemap exceeds 50 MB uncompressed (the protocol
  size limit). Non-fatal: the body is still read so other findings surface.
  Checked on every document that was read as a sitemap: a URL set, an index, a
  text file or a feed, submitted or listed by an index, compressed or not. Each
  sitemap in an archive is checked on its own, under its `#archive-member:` ref,
  also one that is not read there, such as an index.
- `PROTOCOL_DUPLICATE_LOC` — two entries share a **byte-identical** `loc`
  (`info`: Google counts duplicates once). A sitemapr lint: sitemaps.org is
  silent on duplicates (ADR-005).
- `PROTOCOL_URL_EQUIVALENT` — two entries' `loc` values differ in raw bytes
  but share the same URL key. This sitemapr lint reports the resolved URL
  (`info`). The key follows the WHATWG URL standard with RFC 3986
  percent-triplet normalization (ADR-005 amendment, 2026-12-16).
- `PROTOCOL_PRIORITY_OUT_OF_RANGE` — `priority` outside `[0.0, 1.0]` (`info`;
  `warning` under `yandex`)
- `PROTOCOL_CHANGEFREQ_INVALID` — `changefreq` not in the enum (`info`)
- `PROTOCOL_LASTMOD_INVALID` — `lastmod` not in one of the six W3C date forms
  (sitemap-spec.md §4), or an RSS `pubDate` not a valid RFC 822 one. For a feed
  the message names the feed's own element (`pubDate`, `updated`, `modified`).
  `warning`
- `PROTOCOL_LASTMOD_DATE_ONLY` — `lastmod` without a time (a day, a month or a
  year); strict-only `info`
- `PROTOCOL_LASTMOD_ALL_IDENTICAL` — all/most `lastmod` values identical;
  `warning`. Corpus-level (`subject_type = "document"`): engines may distrust and
  disregard such dates (Bing).
- `PROTOCOL_LASTMOD_LOOKS_GENERATED` — not checked by sitemapr; the row is
  `validator-only`. It compares `lastmod` with the time the sitemap was fetched,
  so the same source would give different results from one run to the next.
- `PROTOCOL_URL_INVALID_ESCAPE` — malformed percent-encoding in a URL field
  (e.g. `%zz`); a genuine RFC-3986 violation (`error`)
- `PROTOCOL_URL_NOT_ESCAPED` — `loc` is not written in escaped RFC-3986 form
  (sitemaps.org: URLs "must be URL-escaped"; follow RFC-3986/3987 — ADR-005).
  `info` when the raw `loc` is a valid IRI (RFC-3987) whose URI form is what
  crawlers fetch; `warning` when it contains a character illegal in both a URI
  and an IRI (raw space, `<`, `>`, `{`, `}`, a control character, …). XML entity-escaping of
  `& ' " < >` stays a Layer C concern (`SCHEMA_INVALID`), not this code.
- `PROTOCOL_LOC_MISSING` — an entry has no usable address, so it gives no URL
  (`error`). Three cases, told apart by the message:
  - a core `<url>` or `<sitemap>` whose `<loc>` is absent, empty, blank or in
    another namespace. A `<url>` stays a row without a URL, a `<sitemap>` is
    skipped. The ref is the entry's own (`#entry:<n>`, or `#index-child:<n>:…`,
    whose URL part is `NA` when the `<loc>` is absent and empty when it is
    blank);
  - a feed's `<item>` or `<entry>` without a link that has an address. It stays
    a row without a URL, with the ref `#entry:<n>`;
  - an element that looks like an entry and is none, which is skipped. It has no
    entry number, so `subject_type` is `"field"`, the ref `#field:<name>` with
    the name as written, the message gives its position and the excerpt its
    namespace. It is one of
    - a direct `<url>` or `<sitemap>` child outside the root's namespace and the
      sitemaps.org one (`<url xmlns="">`, `<x:url>`);
    - a `<sitemap>` in a `<urlset>`, or a `<url>` in a `<sitemapindex>`;
    - an entry whose name has a capital letter (`<URL>`), as XML names are
      case-sensitive;
    - an RSS `<item>` beside the `<channel>`, or in a namespace; an Atom
      `<entry>` outside the feed's namespace. One with a prefix belongs to an
      extension, which both formats allow, and is no finding.

  An entry whose address refers to an XML entity that is not read, as it is in
  another file, has a problem and no finding: the address is not known to be
  wrong. The same holds for elements inside an entity.

  Reported for a submitted document and for every sitemap, index or feed read
  through an index or in an archive. It is reported next to `SCHEMA_INVALID` or `SCHEMA_UNKNOWN_NAMESPACE`, which name
  neither the entry nor the reason. A text sitemap has no entries that could
  lack an address, and never gets it. `read_sitemap()`, `audit_sitemap()` and
  `probe_url()` record the same entries as problems, except that an expanded
  index has one problem for all its entries with an empty or missing `<loc>`.
- `PROTOCOL_LOC_MULTIPLE` — a core `<url>` or `<sitemap>` has a second `<loc>`
  with another address (`error`). Only the first is read, so the other page or
  sitemap is lost. A second spelling of the first URL, by the key of
  `PROTOCOL_URL_EQUIVALENT`, loses nothing and gives no finding; only plain
  ASCII URLs of up to 512 characters are compared that way. The excerpt is the first lost address. Reported wherever
  `PROTOCOL_LOC_MISSING` is, with the same refs, and as a problem by the same
  calls. An entry whose first `<loc>` is blank gets `PROTOCOL_LOC_MISSING`
- `PROTOCOL_URL_NOT_ABSOLUTE` — `loc` is not an absolute `http`/`https` URL
- `PROTOCOL_URL_NO_HOST` — `loc` has no host, or one that is not valid
  (`https://exa mple.test/`); the message says which
- `PROTOCOL_URL_BAD_PORT` — `loc` has a host but an invalid port: above
  65535 (`:99999`) or not a number (`:80x`). Terminal like
  `PROTOCOL_URL_NO_HOST`, in XML and text sitemaps alike; `https://:80/`
  stays `PROTOCOL_URL_NO_HOST`, and a zero-padded valid port (`:00080`) is
  no finding
- `PROTOCOL_URL_TOO_LONG` — `loc` has 2 048 characters or more (XML; the
  text-sitemap variant is `PROTOCOL_TEXT_URL_TOO_LONG`)
- `PROTOCOL_URL_DECODED_TOO_LONG` — **per-engine ruleset code**
  (`ruleset = yandex`, `active`; emitted only under the `yandex` overlay). A `loc`
  whose **percent-decoded whole-URL** length exceeds ~1 024 chars under the
  `yandex` ruleset (`error`). Distinct from `PROTOCOL_URL_TOO_LONG`: different
  threshold (~1 024 vs 2 048), a different measurement basis (decoded whole URL
  vs raw length), and a hard reject vs a `warning`. Runtime `provenance =
  application_choice` (the error-dictionary "1 024" is the `documented` basis it
  rests on). See `docs/sitemap-spec.md` §12.5.
- `PROTOCOL_TAG_DATA_LIMIT_EXCEEDED` — **per-engine ruleset code**
  (`ruleset = yandex`, `active`; emitted only under the `yandex` overlay). Yandex's
  per-tag byte guard ("Data limit exceeded in tag X"): over-long raw tag content
  (~100 B for `lastmod`/`changefreq`/`priority`; ~1 200–1 500 B for `<loc>`),
  surfaced as a `warning`. Distinct from `PROTOCOL_SIZE_EXCEEDED` (a whole-file
  50 MB document limit): this is a per-tag content guard. Runtime `provenance =
  advisory`, so it never drives a hard failure: Yandex documents the 100-byte
  limit, but the `<loc>` limit is tool-observed. See §12.5/§12.7.
- `PROTOCOL_URL_OUT_OF_SCOPE` — `loc` does not share scheme+host+port+path
  prefix with its parent sitemap file. The message names each part that differs
  (scheme, host, port, folder), and the `remediation_hint` has the advice for
  those parts. Both are the same for each ruleset; where Google makes an
  exception, the hint says so
- `PROTOCOL_URL_FRAGMENT` — `loc` contains a fragment (`info`)
- `PROTOCOL_URL_USERINFO` — `loc` contains userinfo: a user name, a password or
  both (`info`)
- `PROTOCOL_IMAGE_COUNT_EXCEEDED` — more than 1 000 images per page entry
- `PROTOCOL_IMAGE_FIELD_INVALID` — an `<image:image>` without a usable address:
  `<image:loc>` is missing, blank, not an absolute `http`/`https` URL, or has no
  valid host and port. One finding per image (`#entry:<n>:image:<m>`)
- `PROTOCOL_VIDEO_FIELD_INVALID` — video extension field fails protocol rules
  (e.g. `duration` outside 1–28 800 s, `rating` outside 0.0–5.0, more than 32
  `<video:tag>`, `uploader` over 255 characters, missing required child), or
  `thumbnail_loc`, `content_loc` or `player_loc` is not an absolute `http`,
  `https` or `ftp` URL with a valid host and port (Google takes a video's files
  over ["HTTP and FTP"](https://developers.google.com/search/docs/crawling-indexing/sitemaps/video-sitemaps)),
  or one of the last two is the `<loc>` of its page, compared as text. The flags
  may be `yes`, `Yes` or `YES`, and the same for no, as in Google's schema
- `PROTOCOL_NEWS_FIELD_INVALID` — news extension field fails protocol rules (a
  bad language code or publication date, or a date without a day, which a
  `<lastmod>` may be), or a required one is missing or blank:
  publication name and language, publication date, title. For both codes a
  missing required field is one finding each, next to the `SCHEMA_INVALID` that
  names neither the entry nor the field
- `PROTOCOL_NEWS_COUNT_EXCEEDED` — more than 1 000 `<news:news>` entries per file
- `PROTOCOL_TEXT_URL_TOO_LONG` — text sitemap URL has 2 048 characters or more
- `PROTOCOL_TEXT_BLANK_LINE` — blank line in text sitemap; strict-only `info`

### Hreflang codes (`HREFLANG_*`)
All `layer = "protocol"` (semantic). Schema-layer structural failures of an
`xhtml:link` surface under the generic `SCHEMA_INVALID` code, never a
hreflang-prefixed one (see `docs/sitemap-spec.md` §5.4).

A `<xhtml:link>` with `media` and no `hreflang` names the page for small screens.
It is no hreflang link: no code below looks at it, and it is no evidence that
these checks had something to look at. The page check skips it as well.
- `HREFLANG_FORMAT_INVALID` — token not in the accepted family (`lang`,
  `lang-REGION`, `lang-Script`, `lang-Script-REGION`, `x-default`); catches
  empty and arbitrary tokens (`english`). Codes are not looked up in a list, so
  `jp` or `xx-YY` passes, except for the regions `UK`, `EU` and `UN`, which
  Google ignores (`warning`); for `UK` the message names `GB`
- `HREFLANG_SEPARATOR_INVALID` — wrong separator/structure (`en_US`, `en--US`)
- `HREFLANG_NONSTANDARD_CASE` — casing deviates from convention (lang lowercase,
  Script Title-case, REGION UPPERCASE, `x-default` lowercase); the original value
  is preserved in evidence. Case alone never gives another code, since "the
  `hreflang` value is case-insensitive" (Google). So `US` alone gets this one: two
  letters alone name a language, and the message says so
- `HREFLANG_DUPLICATE` — two `xhtml:link` entries in one `<url>` share the
  same hreflang value
- `HREFLANG_XDEFAULT_INVALID` — `x-default` present but malformed (`x_default`,
  whitespace-padded) or duplicated
- `HREFLANG_XDEFAULT_MISSING` — `x-default` absent when other hreflang
  entries are present
- `HREFLANG_LINK_ATTR_INVALID` — missing/invalid required attribute (`rel`
  absent or ≠ `alternate`, `hreflang` or `href` absent, or `href` with a scheme
  other than `http`/`https` or without a valid host and port)
- `HREFLANG_HREF_RELATIVE` — `href` is relative; strict-only `warning`

The three codes below are **whole-sitemap / cross-URL** checks
(`subject_type = "document"`; `HREFLANG_NON_RECIPROCAL` is an `error`, the other
two a `warning`). They read the alternate graph the
sitemap *declares* (offline, from the sitemap bytes alone; the live per-page
return-link check is the Layer E `PAGE_HREFLANG_MISMATCH`). Each
individual `<xhtml:link>` may be syntactically valid yet a search engine can
still ignore an incomplete cluster.
- `HREFLANG_MISSING_SELF_REFERENCE` — a URL declares alternate-language links
  but none points back at its own URL. Every page in an hreflang set must
  self-reference or the whole set may be disregarded.
- `HREFLANG_NON_RECIPROCAL` — A links to B as an alternate but B does not link
  back to A. Return links are mandatory; a one-way annotation is ignored.
  **Corpus-boundary policy:** reciprocity is only judged when B is a URL the
  sitemap also submits (an *internal* node). When B lies OUTSIDE the audited
  corpus (an *external* alternate — another host or another sitemap), the
  sitemap cannot state B's return links, so reciprocity is *unknown* and the
  edge is EXCLUDED rather than flagged (no false positive). Self-reference and
  language-consistency read only the corpus's own declarations, so they still
  apply to external targets.
- `HREFLANG_INCONSISTENT_LANGUAGE` — the same target URL is annotated with two
  or more conflicting language tokens across the corpus. Comparison is
  case-insensitive (BCP 47), so a pure casing difference is left to
  `HREFLANG_NONSTANDARD_CASE`, not treated as a language conflict. `x-default`
  is no language and never counts
  ([Google](https://developers.google.com/search/blog/2023/05/x-default)), and a
  language with one region or script of it, `en` and `en-GB` or `zh` and
  `zh-Hans`, is no conflict: the page for a whole language
  ["can be one of the specific pages"](https://developers.google.com/search/docs/specialty/international/localized-versions).
  Two regions, `en-GB` and `en-US`, are one, and so are two scripts.

### Discovery codes (`DISCOVERY_*`)
Emitted under `layer = "discovery"` by `audit_sitemap(from = "root")`
(ADR-012).
- `DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST` — a robots.txt (fetched, or the
  caller's `robots_txt`) declares a sitemap on another host than its own,
  after any redirect of the robots.txt itself.
  sitemaps.org accepts a cross-host sitemap when the robots.txt declares it, so
  this is evidence for the reader, not a defect (`info`). Emitted whether or not
  the declared sitemap works. `evidence.excerpt` names the declaring source,
  the sitemap and both hosts.

A robots-declared sitemap that fails during root discovery reuses the codes a
submitted sitemap would get, at their registered severity and layer:
`FETCH_TIMEOUT` for a timeout, `FETCH_REDIRECT_LIMIT` for too many redirects,
`FETCH_SSRF_BLOCKED` for a refused fetch,
`FETCH_FAILED` for a non-2xx status or an unreachable host;
`UNSUPPORTED_HTML_MASQUERADE`, `UNSUPPORTED_ROOT` and
`UNSUPPORTED_MALFORMED_GZIP` for a body that is not a sitemap. `subject_ref`
stays the sitemap URL, and the message names the robots.txt that declared it.
For a declared sitemap that fetched, its `UNSUPPORTED_HTML_MASQUERADE`,
`UNSUPPORTED_ROOT`, `UNSUPPORTED_MALFORMED_GZIP` and `UNSUPPORTED_FORMAT` rows,
and its `FETCH_BODY_CEILING_EXCEEDED` row for a gzip that inflates past the
decompression ceiling, name the robots.txt also when the row comes from an
index that lists the sitemap, so a declared sitemap that a declared index
lists is still one finding. If the same fetch failure occurs during discovery
and index expansion, the single finding names the robots.txt regardless of
declaration order.
A guessed path that 404s, or that serves HTML or another XML root, is never a
finding.

When no sitemap was read and none is declared because the site itself could not
be read, one finding says why: `FETCH_SSRF_BLOCKED` when its address was
refused, and otherwise `FETCH_TIMEOUT`, `FETCH_REDIRECT_LIMIT` or `FETCH_FAILED`
with the status, and whether the request had the caller's login. It is about the
robots.txt when that request failed (a 404 or 410 is an answer), or else about
the first usual address when none was answered. `subject_ref` is the site.

### Classification / unsupported input codes
- `UNSUPPORTED_ROOT` — root element is neither `urlset` nor `sitemapindex`
- `UNSUPPORTED_HTML_MASQUERADE` — document looks like HTML at the URL that
  was expected to serve a sitemap
- `UNSUPPORTED_FORMAT` — the source could not be parsed as XML or decoded as
  text. The message and `evidence.excerpt` carry the parser's error. Audits
  and batched validation report both failures. Scalar validation reports
  the XML failure but raises `sitemapr_text_parse_error` for a text decoding
  failure. An index child that fetched but failed to parse gets, on the
  child, the finding the same body gets when submitted alone, with the same
  message and excerpt, so a sitemap that failed as both is one finding: this
  code for a body that is not well-formed XML, empty, binary or a `.tar.gz`
  over the network; `UNSUPPORTED_HTML_MASQUERADE` for HTML, gzipped or not;
  `UNSUPPORTED_ROOT` for another root; `UNSUPPORTED_MALFORMED_GZIP` for a
  corrupt gzip; `FETCH_BODY_CEILING_EXCEEDED` for a gzip that inflates past
  the decompression ceiling. A text child that fails to decode gets
  `UNSUPPORTED_FORMAT` on its listed URL, just as in an audit or batched
  validation of that URL. A child read as binary that parses to a
  supported root gets no parse finding. A `.tar.gz` member that fails XML
  parsing or text decoding, or a sparse sitemap member that cannot be put
  back together, gets one on that member alone
  (`subject_ref` `<base>#archive-member:<path>`, the path percent-encoded; its
  excerpt the error), and the archive's other members are still read
  and validated. `error`, matching
  `sitemap-validator`, which emits the same code for a fatal XML parse error
- `UNSUPPORTED_FEED` — sitemap index child points at a feed in an unrecognized
  dialect (a `<feed>` in a non-Atom namespace); supported feeds (RSS 2.0 /
  Atom 0.3/1.0) are parsed into rows instead
- `ENGINE_UNSUPPORTED_SITEMAP_FORMAT` — the source's parsed format is one the
  selected engine does not accept, though sitemapr parsed it (parse capability
  is orthogonal to engine acceptance, spec 12.3). Yandex rejects RSS 2.0 /
  Atom 1.0 / Atom 0.3 (parse-then-reject). Distinct from `UNSUPPORTED_FEED` (an
  unrecognized dialect). Emitted only under an engine overlay; the baseline
  never emits it.

### Decompression codes
Emitted under `layer = "decompression"` by `validate_sitemap()` when it inflates
a gzip stream or extracts a bounded local `.tar.gz` archive. The parse API
(`read_sitemap()`) surfaces the same events as classed conditions instead
(architecture.md §3); Layer F promotes them to findings.
- `UNSUPPORTED_MALFORMED_GZIP` — gzip stream is corrupt or truncated (`error`,
  `subject_type = source`). A `.gz` member of an archive gets one on that member
  alone (`subject_ref` `<base>#archive-member:<path>`), and the archive's other
  members are still read and validated. A member that inflates past the ceiling
  is no such member: it may be a bomb, so it ends the read of the archive
- `UNSUPPORTED_MALFORMED_ARCHIVE` — tar.gz extraction failed on a truncated /
  garbage tar (`error`, `subject_type = archive-member`). Audits and batched
  validation also report this code on the archive base when it contains no
  regular files. Scalar validation raises `sitemapr_empty_archive` in that case.
  A member whose name is not valid UTF-8 gets one on that member alone
  (the name percent-encoded in the ref and the excerpt). The other members
  are still read and validated.
- `DECOMPRESS_TOO_MANY_FILES` — the archive exceeds the 100-file cap (ADR-003;
  `error`, `subject_type = source`)
- `DECOMPRESS_NOT_SITEMAP` — an archive member is not a parseable sitemap and was
  skipped, one per member (`info`, `subject_type = archive-member`)

Each sitemap in an archive is checked on its own, as the children of an index
are (#67). Its findings have the member's ref as their base, an entry number
counts within the member, and so do the limits on URLs and news entries, the
search for duplicates and the check for identical dates. An hreflang link to a
page of another member leads out of the sitemap, so whether that page links back
is not known.

### Encoding codes (`ENCODING_*`)
Emitted under `layer = "classification"`.
- `ENCODING_BOM_DECLARATION_CONFLICT` — BOM and XML declaration disagree;
  `info` → `warning` in strict
- `ENCODING_CONFLICT` — HTTP charset, BOM, and XML declaration are
  inconsistent; `info`
- A sitemap that an index lists, at any level, gets the encoding findings it
  gets when it is submitted alone, on its own URL
- In an archive, each sitemap member gets the encoding findings the same file
  gets alone, on that member (`subject_type = source`, `subject_ref`
  `<base>#archive-member:<path>`, the path percent-encoded). Sitemap members are
  the `.xml` and `.txt` files, also as `.gz`, that hold a `urlset`, a
  `sitemapindex`, a feed or text, even when the archive reader skips or cannot
  parse them. A text member's valid lines are still read and validated

### Index expansion codes (`INDEX_*`)
- `SITEMAP_INDEX_NESTED` — a `sitemapindex` appears as a child of another
  `sitemapindex` (`error`: Google says nested indexes "aren't supported").
  sitemapr still expands it. As with every finding on what an index leads to, it
  names the submitted index and the child, not the index in between. So a child
  that two indexes below one submitted index list gives one finding, and an
  entry that closes a loop gives `INDEX_CYCLE_DETECTED` in its place
- `INDEX_CYCLE_DETECTED` — a child URL creates a cycle (self-ref, A→B→A, etc.;
  `warning`: the looped index was already read). The child it names is the
  listed address that leads back, itself or over a redirect, to an index read
  earlier. A sitemap that a second index lists, or that a redirect leads to
  again, is no cycle and no finding
- `INDEX_DEPTH_EXCEEDED` — recursion depth exceeded the configured limit (3)
- `INDEX_CHILD_COUNT_EXCEEDED` — child count cap reached, or an index has more
  entries than the 50,000 that the protocol allows, repeated ones included
- `INDEX_TOTAL_SITEMAPS_EXCEEDED` — traversal-wide sitemap budget reached. It
  counts requests, answered or not, and those robots.txt names from a site root.
  Also where the indexes list more than ten times as many entries together
  (`subject_type = "report"`; report-scoped truncation, not a child error)
- `INDEX_TOTAL_URLS_EXCEEDED` — traversal-wide URL budget reached
  (`subject_type = "report"`)
- `INDEX_CHILDREN_NOT_READ` — the call has `offline = TRUE`, so the sitemaps
  the index lists were not read (`subject_type = "report"`; the message says how
  many; ADR-015)
- `INDEX_CHILD_OUT_OF_SCOPE` — **per-engine ruleset code** (`ruleset = overlay`,
  `active`; emitted under *any* engine overlay, never on a baseline call). An
  advertised child sitemap falls outside the index's child scope
  (sitemap-spec §12.2b): every engine requires the child on the same authority
  as the index, and google additionally requires it in the same-or-lower
  directory. The index-child scope axis is separate from the (a) page-scope
  axis. Under google the same-site part is waived for a child on another site
  that the context's authority evidence covers, as Google does for a cross-site
  submission (§12.9, #120). The directory part is not: Google states no waiver
  of it. One row per out-of-scope child.

### Page codes (`PAGE_*`)
Emitted under `layer = "page"` by the opt-in per-URL live page inspection
(`validate_sitemap(inspect_pages = TRUE)`); all eleven carry
`subject_type = "page-url"` and none is strict-only. Each advertised page is
fetched once under the SSRF-guarded fetch policy and every check reads that one
artifact. Governed by `docs/design/layer-e-page-inspection.md`; the per-engine
interpretation rules (the `noindex` fold, hreflang reconciliation) are
`docs/sitemap-spec.md` §13.

**Positive evidence only.** Every check below fires solely on an *observed*
fact. A page whose relevant channel is absent, unparseable, or never fetched
produces no row for that check rather than a speculative one; the
`page_coverage` attribute on the findings tibble records how much of the corpus
was actually inspected. When a limit of `page_limits()` ends the inspection, one
`info` finding about the call says which, and how many of the chosen pages were
read: `INSPECTION_SAMPLE_CAP_HIT` for a sample, `INSPECTION_FULL_CAP_HIT` for
all pages.

Fetch outcome — one row per page at most, since these are terminal:
- `PAGE_FETCH_FAILED` — the page could not be retrieved: transport failure,
  truncated response, or an HTTP protocol error (`error`). The message says what
  happened in words, such as "the request timed out after 30 s"
- `PAGE_SSRF_BLOCKED` — the fetch was refused by the SSRF guard (`error`)
- `PAGE_STATUS_ERROR` — the page terminates on a 4xx/5xx (`error`). A sitemap
  should advertise URLs that resolve.
- `PAGE_STATUS_REDIRECT` — the page resolves (2xx) but at a *different* final
  URL than the advertised `loc`, after at most 10 redirects (`warning`; the
  message has the number). Advertising the pre-redirect address wastes crawl
  budget and splits signals.
- `PAGE_REDIRECT_CHAIN` — the page is behind more than the 10 redirects Google
  follows, or `max_redirects` (default 20) ran out before a terminal response
  (`error`)

Canonical (`rel=canonical`, read from both the HTML `<link>` element and the
HTTP `Link` header):
- `PAGE_CANONICAL_MISMATCH` — the page declares a canonical target that is not
  the advertised `loc` (`warning`). Comparison uses the shared ADR-005 canonical
  key (fragment dropped), so a purely cosmetic difference does not fire. An
  address that cannot be read, beside one that can, counts as another target.
- `PAGE_CANONICAL_MISSING` — the page declares no `rel=canonical` at all, or
  none whose address can be read; the message says which (`info`)
- `PAGE_CANONICAL_RELATIVE` — an observed canonical is written as a relative
  reference (`info`). **HTML-`<link>` channel only:** RFC 8288 §3 explicitly
  permits a relative target in the `Link` header, so flagging the header form
  would be a false positive. Independent of the mismatch verdict — a relative
  canonical resolving to the advertised `loc` is consistent and still reported,
  and one resolving elsewhere earns both codes.

Indexability directives — the two channels are reported separately, because the
remediation differs (edit the page vs. edit the server config):
- `PAGE_META_ROBOTS_NOINDEX` — the effective directive is `noindex` and a
  robots meta tag carries it: `<meta name="robots">`, or the tag of the engine's
  own crawler (`error`)
- `PAGE_XROBOTSTAG_NOINDEX` — the effective directive is `noindex` and the
  `X-Robots-Tag` header channel carries it (`error`)

Both are decided by the three-stage fold of spec §13.2 (extract per channel,
filter to the directives applying to the selected crawler, then apply the
engine's fold rule), not by a naive "`noindex` anywhere wins". A rule for another
crawler, such as `googlebot-news` or one we don't know, counts for no engine. The
message names the tag or header that has the `noindex`, and `evidence.excerpt`
holds only the rules that counted. The engines
diverge on an explicit conflict: Google and Bing fold toward the restrictive
reading, Yandex toward the permissive one. Where Yandex's reading keeps the page
indexable, the finding is a `warning`.

- `PAGE_HREFLANG_MISMATCH` — the page's declared hreflang alternate set
  disagrees with the set the sitemap declares for the same URL (`warning`).
  This is a **reconciliation** check, not a presence check: the two methods are
  officially equivalent, so a page carrying no on-page hreflang while the
  sitemap does is not a defect and emits nothing (spec §13.3). It fires only
  when both sets are non-empty and they disagree.

### Robots codes (`ROBOTS_*`)
Emitted under `layer = "robots"` by the opt-in
robots allow/disallow check (`validate_sitemap(check_robots = TRUE)`). Two of
the four codes are `subject_type = "page-url"` (the listed-URL check); one is
`subject_type = "source"` (the sitemap document itself), and one is
`subject_type = "report"` (what the check left out of its requests). The
listed-URL check
tests every absolute http(s) `<loc>` a sitemap advertises against its governing
robots.txt, using the sibling `robotstxtr` package (its faithful Google matcher
and HTTP-status→policy semantics). Each distinct origin's robots.txt is fetched
once, under the safety settings and the User-Agent of the call and without the
caller's other headers and login (seor ADR 0016 §1 and §3); matching is offline,
so all advertised URLs are checked with no sampling. An allowed URL produces no
row.
- `ROBOTS_DISALLOWED` — a sitemap-listed URL is disallowed by robots.txt
  (`error`). Evidence carries the matched rule: `type: value` in `excerpt`
  (e.g. `disallow: /private`) and the one-based robots.txt line in `line`.
  The message names the group the rule is in: the crawler's own, or `*` where
  robots.txt has none for it. Under the rules of an engine the crawler is that
  engine's own, unless the caller names one (ADR-009 §1). Advertising a URL that
  robots.txt blocks is a well-known SEO defect.
- `ROBOTS_INDETERMINATE` — robots.txt could not be fetched or evaluated (a
  5xx/timeout/network/TLS failure or a refused request), so the decision is
  undetermined (`info`). The message says why in words, with the status of an
  HTTP error. For a refused request `evidence` has the `reason_code`,
  the excerpt is `refused (<code>)` and the message names the host. A 404/410
  robots.txt is allow-all and produces no row.
- `ROBOTS_HEADER_HELD_BACK` — sitemapr's own requests to a site carried a header
  or the login of `request_policy()`, and the check asked for the robots.txt of
  that site without it, as a crawler does. One finding for each site, whatever
  the answer was. `evidence.excerpt` has the names of the headers; their values
  are in no result. When root discovery had read the same robots.txt with them,
  the message says whether the two got the same answer, and whether the check
  used that copy: it does when the site answers the check 401 or 403 itself. Not
  a fault of the sitemap. `info`. (See seor ADR 0016 §3.)
- `ROBOTS_SITEMAP_DISALLOWED` — the **sitemap document itself** is disallowed by
  its own robots.txt (`error`, `subject_type = "source"`). A site that both
  advertises a sitemap and forbids crawlers from fetching it contradicts itself;
  the remediation (fix robots.txt or move the sitemap) is different from that of
  a blocked listed URL, which is why it is a distinct code. Evidence carries the
  matched rule exactly as `ROBOTS_DISALLOWED` does. Scope and limits:
  - The url tested is the sitemap **as requested** (the advertised/submitted
    address a crawler matches against robots.txt), not the post-redirect final
    url; the finding still anchors to the document's `source` subject_ref.
  - Only the top-level source documents of a call are tested. Sitemap-index
    children are fetched during expansion and are out of scope in v1.
  - A non-http(s) source (a local file) has no governing robots.txt and is
    skipped.
  - An undecidable robots.txt produces **no** document-level row: there is no
    `source`-scoped analog of `ROBOTS_INDETERMINATE`, and the listed-URL check
    already reports the same unfetchable robots.txt for that origin. Where the
    sitemap lists no URL there, the run manifest alone gives the reason, a
    refusal's code included.

`robotstxtr` is an optional dependency (`Suggests`); when it is not installed,
or cannot take the safety settings (before 0.4.0), and `check_robots = TRUE`,
`validate_sitemap()` makes no robots.txt request and signals a classed warning
(`sitemapr_robots_unavailable`) naming the install command rather than emitting
a finding — the findings table describes the sitemap, not the user's setup.

---

## Per-engine ruleset extension (ADR-009)

Governed by `docs/decisions/ADR-009-per-engine-validation-profiles.md` and
`docs/sitemap-spec.md` §12. Per-engine sitemap validation (baseline
`sitemaps.org` plus opt-in `google` / `bing` / `yandex` overlays) is exposed
**additively**: the ten-column result above is schema v1 and never changes; the
per-engine context rides a versioned, engine-aware surface (ADR-009 §5/§6). This
section is the contract for that additive surface, and the surface **ships**:
`validate_sitemap_ruleset()` / `validate_sitemaps_ruleset()` are the engine-aware
entry points, `sitemap_rulesets()` enumerates the selectable values,
`ruleset_revision()` returns a ruleset's published revision, and
`ruleset_context()` / `ruleset_context_child()` build the `context` axes.

### Additive output-tibble fields (schema v2, engine-aware)

A baseline call (`sitemap_ruleset = "sitemaps.org"`, no engine context) returns
exactly the pinned ten columns. When an explicit engine `sitemap_ruleset` is
selected through the versioned engine-aware entry point, the result carries these
additional columns:

| Column | Type | Description |
|---|---|---|
| `ruleset` | `character` | The `sitemap_ruleset` the finding was produced under: `"sitemaps.org"` / `"google"` / `"bing"` / `"yandex"`. Value set owned by `docs/sitemap-spec.md` §12.0; extensible. |
| `ruleset_revision` | `character` | The published revision string of that ruleset (ADR-009 §1/§7), so cross-repo consumers can pin a compatible version. |
| `context` | `list` | Named list of the **independent** context axes active for the finding (ADR-009 §1; there is deliberately no single `profile` scalar): `submission_channel`, `discovery_provenance`, `property_scope` (`NA`, or one or several Search Console properties), and the **structured** `authority_evidence` (never a boolean — see §12.1). As given for the call, also on the findings of the sitemaps that an index lists; only `ENGINE_UNSUPPORTED_SITEMAP_FORMAT` on a listed feed has that of a child without evidence. |
| `provenance` | `character` | Exactly **one** of the seven ADR-009 §0 tags for the rule that produced this finding (see below). One fact, one tag. |

`ruleset` is promoted to a top-level column (the most-filtered axis); the
remaining axes live inside the `context` list-column to keep the top-level shape
narrow. These fields are additive: legacy/baseline callers never see them, so the
schema-v1 contract holds byte-for-byte.

### An audit's table (`rulesets`)

`audit_sitemap(checks =)` can apply several rulesets at once (ADR-009 §5). Its
table then has the ten columns and one more:

| Column | Type | Description |
|---|---|---|
| `rulesets` | `character` | The rules the finding falls under, in the order of `sitemap_rulesets()`, such as `"sitemaps.org, google, bing"`. |

- One row per problem: the rows of the engines' tables with the same code,
  subject, severity and message are one. Where an engine rates a problem
  differently, it has a row of its own. An engine that accepts what the others
  report is missing from the text.
- `INDEX_CHILD_OUT_OF_SCOPE` names what an engine allows. A row for several
  engines says "same site", which such a child breaks under each of them. A
  child on another site that a cross-site submission covers for Google, but
  outside the index's folder, has two rows: Google's names the folder, that of
  the others the site.
- The cap per code counts these rows, and keeps at least one for each severity
  and set of rulesets. `REPORT_TRUNCATED` names the rulesets of the rows it
  stands for.
- `audit_findings(x, ruleset = "google")` returns one engine's table with all its
  additive fields, as `validate_sitemap_ruleset()` does.

Without an engine in `checks` an audit has the ten columns.

### Provenance vocabulary

`provenance` records how a rule's authority was established, and — critically —
**whether the finding may be a hard verdict**. Executable classes may drive an
engine-specific validity failure; diagnostic classes only soften/annotate and
**never** produce a hard failure under their ruleset (ADR-009 §0; §12.0):

- **Executable** — `documented` (quoted from the engine's current primary
  source), `inherited_protocol` (explicitly inherited from the sitemaps.org
  baseline), `application_choice` (a named sitemapr product decision).
- **Diagnostic only** — `inferred`, `documentation_gap`,
  `documentation_conflict`, `advisory`.

Provenance is a **per-finding** field, not per-code metadata, because the *same*
shared code can carry *different* provenance under different rulesets (e.g. a
size limit is `documented` under the baseline but `inherited_protocol` under an
overlay that repeats it). That is why `provenance` is not a `findings-registry.csv`
column — the CSV records per-code catalog facts only.

There is **no** `documented (tester)` tag: empirical tester behavior (e.g. the
Yandex file-analysis tool) enters as `application_choice` (executable) or
`advisory` (diagnostic), never as `documented` (§12.0).

### Registry `ruleset` column

`findings-registry.csv` gains one additive per-code column, `ruleset`:

- `baseline` — a shared code that applies under **every** ruleset (by
  inheritance), *including a baseline call*. All pre-ADR-009 codes are
  `baseline`; for the sibling validator this is a semantic no-op.
- `overlay` — a code that applies under **every engine overlay but never on a
  baseline call**. The sole example is `INDEX_CHILD_OUT_OF_SCOPE`. All three
  overlays check the protocol's same-site requirement (sitemap-spec §12.2b).
  Google also checks that the child is in the same or a lower directory.
- an engine name (`google` / `bing` / `yandex`) — a **genuinely engine-specific**
  code (ADR-009 §6). Only mint one where semantics differ from an existing code;
  otherwise reuse the existing code and let the runtime `ruleset`/`provenance`
  fields carry the engine context.

The cell describes **where the emitter is reachable**, not where the rule feels
like it belongs. A cell that disagrees with its own emitter manufactures a
cross-port *baseline implementation gap* out of what is really an overlay
capability — `INDEX_CHILD_OUT_OF_SCOPE` was minted as `baseline` against an
emitter that returns empty on the baseline path, and the sibling filed and
worked a gap that never existed (SITE-crjgvsht, sibling SMV-xalhuaxt). Verify a
new cell by running the code under `sitemap_ruleset = "sitemaps.org"` and under
each overlay; reading the emitter is not enough.

Three engine-specific codes are minted, all `ruleset = yandex` and all `active`:
`PROTOCOL_URL_DECODED_TOO_LONG` and `PROTOCOL_TAG_DATA_LIMIT_EXCEEDED` (see the
Protocol codes above) and `ENGINE_UNSUPPORTED_SITEMAP_FORMAT` (see the
Classification codes). They were registered ahead of their emitters under a
`deferred-ruleset` status, which the implementation slices then retired; the
status value is still accepted by `tools/check-findings-registry.R` for the next
code registered ahead of its emitter, but **no row carries it today**.

Being `active` here means "emitted when the `yandex` overlay is selected", not
"emitted on a baseline call". A baseline run never produces an engine-specific
code — the `ruleset` column, not the `status` column, is what scopes them.

#### Consumers must read the column, not the layer

Anything that reports *which checks ran* has to gate on `ruleset` as well as
`status` and `layer`. The report's Checks section did not, and marked all four
non-`baseline` codes `passed` on a baseline `validate_sitemap()` — their layers
had run, so layer membership alone waved them through, and the passed tally was
inflated by the same four (SITE-lbhbltzf). Correcting the registry cell does not
by itself correct a consumer that never reads it. A non-`baseline` code is
reported as having run only when the run selected a ruleset that can reach it:
its own engine, or any engine for the `overlay` tier.

#### The run manifest

What a call checked on each source, and what it missed, is kept in one
attribute on the findings tibble, the run manifest (`attr(x, "run_manifest")`,
ADR-014). Its content is internal. Four documented attributes are written from
it, and sitemapr never reads them back, so changing one by hand changes no
report:

| Attribute | Content |
|---|---|
| `layers_run` | Layers that ran and may have left no finding: `robots`, `schema`, `discovery` |
| `page_coverage` | What page inspection covered, only with `inspect_pages = TRUE` |
| `ruleset_run` | The engine rulesets the call selected, only under an overlay |
| `source_checks` | Page scope and lastmod checks per source, see below. In an audit of several rulesets a first column `ruleset` tells them apart |

The manifest also holds what only the report and `compare_sitemap_audits()`
need: the real total of each code the report cap cut short, a digest of all its
rows, and the evidence below. When a call has several
sources, their manifests are joined, a clean source's included.
Checks and totals are kept per ruleset, so one run can hold several, and totals
also for the whole table, one per row.

For each source and each check stage, the evidence says whether the stage checked
the source, had nothing to check, missed it or was not requested, with a reason.
`R/check-stages.R` maps every active code to its stage. From the evidence every
active code gets one verdict per ruleset (`check_verdicts()`), which the report
displays:

| Verdict | Evidence |
|---|---|
| fired | The findings have the code. Any gap is named beside it |
| passed | Checked on at least one source; every other source checked or proven to have nothing for the check |
| partly checked | Checked on something, nothing found, and something missed; the gap is named |
| not applicable | Every source is proven to have nothing for the check |
| not run | Anything else: not requested, another ruleset, unread input or no evidence |

A findings tibble without a manifest, built by hand or by an older version,
proves nothing beyond its own rows: every other check is "not run: no evidence".
The same holds for a tibble whose rows changed after the run, such as by a
filter: the manifest keeps the number of rows of each code to tell. The order of
the rows does not matter. Do not bind the tibbles of several runs. A run with no
findings adds no rows, so its gaps would be lost unnoticed. Pass all sources to
`validate_sitemaps()` instead.

#### The run stamp: `attr(x, "ruleset_run")`

Which ruleset a call selected is recorded as an attribute on the findings
tibble, alongside `layers_run` and `page_coverage`. The additive `ruleset`
*column* carries the same name but **per row**, so it cannot answer the question
on the run that matters most: an overlay run that finds nothing has the column
and no values in it, leaving the engine unrecoverable exactly when every gated
check passed cleanly. That is the same class of fact `layers_run` exists for —
one the run knows and the result forgets — and it is an attribute for the same
reason: the ten-column contract is public, so a column would be a migration.

The alternative considered was reading the engine off the column and reporting
the gated codes `not-run` whenever it held no value. It was rejected: it makes a
check's reported state depend on whether an *unrelated* check happened to fire,
so a cleaner sitemap would vouch for fewer checks than a dirtier one. Only a
selected overlay is stamped; a baseline call has no `ruleset_run`, and its
absence reads as "no overlay proven" — correct for a baseline run, an older
result, and a hand-built tibble alike.

#### Source evidence for page scope and lastmod

The optional `source_checks` attribute on findings records the document
reference (`source`), registry `code`, `state`, `reason` and `complete` flag
for page scope and the three lastmod checks. It adds no finding columns.
The validation and audit paths retain evidence from clean sources even
when their findings tables have zero rows. The report uses these states.

* `passed` and `fired` describe an eligible check and its outcome before the
  report cap. An issue may be informational.
* `not-applicable` means the input or mode excludes the check. For example,
  an index lists child files, so its dates are checked but page scope does
  not apply. The lastmod heuristic needs at least two valid page dates.
* `missing-context` means the check needed a sitemap origin.
* `blocked` records a source failure, a gap in index traversal, or dates and
  addresses inside an XML entity, which are not read.

The last two states are incomplete: for the verdict, both are something
missed. The other checks have their evidence in the manifest alone. A
recorded layer never establishes a pass.

Rejected children retain their own references. So does each archive member, read
or not; an archive with a member that was read has no row of its own.
Traversal caps use a separate budget reference. Nested indexes have no
page checks and their own dates are unobserved. When several children
redirect to one final URL, each visit is checked as its own document, and
the report combines the outcomes at that URL: a check that fired for one
visit fired.

The report pairs a retained invalid date with a schema failure on the same
document's lastmod field. The protocol finding supplies the entry reference
and bounded excerpt. Both findings remain in the original table. An
unpaired protocol finding can come from a feed, so it does not trigger
the sitemap-specific date correction.

### Migration note

Backwards compatibility is preserved **by construction** (ADR-009 §5):

- **No change to legacy output.** The default `sitemap_ruleset` stays
  `sitemaps.org`; a default/baseline `validate_sitemap()` returns the pinned
  ten-column schema v1, unchanged. The additive fields appear only when an engine
  ruleset is explicitly selected via the versioned engine-aware surface.
- **No silent default switch.** Selecting an engine is always explicit; there is
  no implicit fall-through to `google` or any overlay. Any change of the *default*
  ruleset rides an explicit, documented **major-version** migration.
- **Additive registry.** The `ruleset` column defaults to `baseline` for every
  existing code (a no-op for current consumers). Non-`baseline` rows apply
  either to all engine overlays (`overlay`) or to one named engine.
- **Cross-repo cadence.** sitemapr's registry stays canonical; the sibling
  `sitemap-validator` adopts the additive `ruleset` column and any engine codes on
  its own version cadence. A shared-artifact shape change (the new CSV column) is
  coordinated, not silent. ADR-009 §7 obliges each repo to publish both its
  schema/ruleset revisions **and** its supported sibling-version ranges. Both
  halves are met: `ruleset_revision()` publishes a dated revision per ruleset,
  and `sitemap_contract()` publishes the contract identity and the range map —
  see [Published contract identity](#published-contract-identity).

---

## Cross-implementation alignment

sitemapr and its TypeScript sibling `sitemap-validator` are two implementations
of one spec. `findings-registry.csv` is the shared source of truth that keeps
their finding codes comparable. **sitemapr's names are canonical**; the
validator aligns to them (see the tracking issues in each repo). The
`validator_code` column records the validator's *current* spelling so the
alignment is mechanical.

### Published contract identity

ADR-009 §7 requires each repo in the three-way contract to publish its
schema/ruleset revisions **and** the sibling-version ranges it is known to work
against. sitemapr publishes both through one exported accessor,
`sitemap_contract()`:

| Field | Value at this revision | Meaning |
|---|---|---|
| `contract_id` | `sitemapr.findings/v2` | Findings-contract generation |
| `contract_version` | `2` | The ten pinned columns plus the ADR-009 additive ruleset fields |
| `legacy_contract_version` | `1` | The ten pinned columns alone |
| `registry_revision` | `2026-12-25.3` | Revision of `findings-registry.csv` |
| `ruleset_revisions` | `google` at `2026-12-25`, the others at `2026-12-24` | Same values `ruleset_revision()` returns singly |
| `sibling_versions` | `sitemap-validator >= 1.0.0, < 2.0.0`; `robotstxtr >= 0.3.1.9000, < 0.5.0` | Ranges this build is known to work against |

Three decisions are embedded in that table and are the contract, not incidental:

1. **One combined revision, not one per artifact.** The registry, the column
   set, and the ruleset set have never moved independently — every change so far
   was a coordinated cross-port event — so publishing three separately advancing
   revisions would only create three chances to disagree. The per-ruleset map is
   nested inside the single identity rather than versioned beside it.
2. **The shape is the siblings' shape, not a third dialect.** `sibling_versions`
   is a named map of package → comma-separated range expression, matching
   robotstxtr's `robots_engine_contract_v1()$sibling_versions` and
   `sitemap-validator`'s `SIBLING_VERSIONS`. Those two repos already published
   ranges in this form; sitemapr was the one that did not, so it adopts theirs.
3. **robotstxtr publishes its own table and appears in sitemapr's.** It is not
   folded into sitemapr's as a subordinate: it owns robots.txt behavior
   (ADR-009 §7) and declares its own ranges. sitemapr lists the robotstxtr range
   it consumes, and robotstxtr lists sitemapr — the two declarations are
   reciprocal, and each repo remains the authority on its own.

`registry_revision` is a value a sibling pins against, so it must not be allowed
to go stale. Its form is `YYYY-MM-DD`, or `YYYY-MM-DD.N` for the Nth registry
change of one day: a bare date is the first, so a second change on
2026-12-15 publishes `2026-12-15.2` (never `.1`), and the suffix compares as a
number (`.10` follows `.9`). Values already published keep their bare date.
Two guards keep it honest. `tools/check-findings-registry.R` compares the
committed CSV's md5 against `findings_registry_digest()`, so editing the
registry without a new digest fails the gate. `tools/check-registry-revision.R`,
a host gate of the full tier, compares the pushed commit with its merge base on
main and refuses a registry whose bytes changed while
`findings_registry_revision()` did not advance past main's, and any revision
older than main's or dated after tomorrow; given no base it skips with a notice
(SITE-hqngpguh). A revision string nobody is obliged to maintain is worse than
publishing none.

### Naming conventions (canonical)
- **Protocol semantic codes** use the `PROTOCOL_` prefix (not the validator's
  abbreviated `PROTO_`).
- **Encoding codes** use `ENCODING_` and the `classification` layer (not
  `PROTO_*` at the protocol layer).
- **Unsupported/unclassifiable content** uses the `UNSUPPORTED_*` prefix (not
  the validator's `CLASSIFY_*`).
- **Nested-index** is `SITEMAP_INDEX_NESTED` and **unsupported root** is
  `UNSUPPORTED_ROOT` — both match the SPEC prose, which the validator's
  implementation (`INDEX_NESTED_INDEX`, `CLASSIFY_UNSUPPORTED_ROOT`) had drifted
  from.
- Subject types use sitemapr's vocabulary. The validator's `job` subject maps to
  `report`; its `sitemap`/`sitemap-index` map to `document`/`index-child`;
  `url-entry` → `entry`; `text-line` → `entry` (with a `#line:` ref);
  `archive-entry` → `archive-member`; `schema-profile` → `document`.
  Measured against this mapping, 75 of the 82 comparable rows agree. The
  remaining divergences are deliberate on sitemapr's side and a conformance
  harness must not expect subject equality on them: `SCHEMA_INVALID` varies by
  emission (`field` for a located element, `document` for a document-generic
  failure — the CSV records `field` as its base); `UNSUPPORTED_ROOT` is `source`
  because at classification time the bytes are not yet known to be a sitemap,
  uniformly with the other eight classification-layer codes; and
  `PROTOCOL_URL_INVALID_ESCAPE` / `PROTOCOL_DUPLICATE_LOC` point at the
  offending `entry` where the validator points at the document, which is
  strictly more precise.

### Subject-ref grammar: a coordinated breaking change

The grammar above **replaced** an earlier form, and the change is breaking on
both sides of the port:

```
was   sitemap://example.com/index.xml#index-child:https://example.com/a.xml
now   https://example.com/index.xml#index-child:3:https%3A%2F%2Fexample.com%2Fa.xml
```

The validator's own earlier form was `sitemap#index-entry:<n>` — an ordinal with
no base and no child URL, and **zero-based**.

Neither old form was adopted as-is. sitemapr's principle was right (anchor to the
parent, identify the child semantically) but its representation had four defects,
and adopting it unchanged would have enshrined all four across both ports:

1. **Scheme collision.** The old base stripped the scheme, so
   `http://example.com/s.xml` and `https://example.com/s.xml` produced one ref.
   Two different documents, one identity.
2. **Ambiguous grammar.** A raw child URL sat unencoded inside a fragment, and a
   child URL may contain `#`.
3. **No duplicate addressing.** A child URL alone cannot distinguish two
   duplicate `<loc>` entries in one index — which matters directly, because
   `PROTOCOL_DUPLICATE_LOC` fires on index children.
4. **Index-base disagreement.** The validator counted from zero; sitemapr
   documented one-based. Any ordinal-bearing form has to settle that.

The target form fixes all four and applies the three rules uniformly rather than
patching the index-child case alone.

**Compatibility.** sitemapr never *parses* a `subject_ref` — it only composes
them — so there is no in-process reader to keep backward compatible, and no
compatibility shim is shipped here. A consumer holding **persisted** reports
written in the old form has to migrate them; the two forms are distinguishable
without ambiguity, since the old one always began `sitemap://` and the new one
never does. The obligation for persisted validator reports sits with the sibling,
which does store them.

`ENCODING_NOT_UTF8` and `ENCODING_BOM_DETECTED` are emitted by both ports.
`ENCODING_NOT_UTF8` follows the sibling's `getNonUtf8XmlReason()` cascade tier
for tier — a non-UTF-8 BOM, then a non-UTF-8 XML-declaration **label**, then
bytes that do not decode — so the two agree on the case that motivated it.

It is a **label** test, not a byte test, and that is deliberate on both sides. A
byte test cannot see a UTF-16 sitemap at all: UTF-16LE ASCII text is bytes below
`0x80` interleaved with NULs, every one of which is a valid UTF-8 sequence
(`U+0000` included). Only the mark and the declaration state what the document
claims to be. The same rule fires on a file declaring `ISO-8859-1` whose bytes
happen to be pure ASCII, which is correct: the declaration is part of the
document and it is wrong.

A conformantly-spelled UTF-16 document therefore produces `ENCODING_NOT_UTF8`
**and no** `ENCODING_BOM_DECLARATION_CONFLICT` — the mark and the declaration
agree with each other, and both disagree with the protocol. Those are two
separate claims, not a contradiction.

Two asymmetries are known and deliberate:

- **HTTP charset tier (sitemapr only).** sitemapr also consults the response
  `Content-Type` charset, below the declaration, following its own documented
  resolution priority (§3 / §11.6). The sibling's cascade stops at the
  declaration. Where only the header speaks against UTF-8, the message blames the
  header and not the file (#154). This is unobservable in the shared fixture
  corpus, whose cases are local files with no response at all.
- **`ENCODING_BOM_DETECTED` on text sitemaps (sitemapr only).** The sibling
  emits this code from `validateXmlProtocol()` and so reports a BOM only on the
  XML path; its text path calls `getNonUtf8TextReason()`, which yields
  `ENCODING_NOT_UTF8` and nothing else. sitemapr's classification layer runs
  once per source and is deliberately format-agnostic, so it reports the BOM on
  both paths. Making it branch on format to match would put format knowledge
  into a layer that has none, to reproduce what looks like an omission rather
  than a decision. Consequence: `text/utf8-bom.txt` is **not** a golden join
  row (SMV-tracked).

### Row status semantics (`status` column)

Two values occur in the registry today, across 99 rows:

- `active` — emitted by the sitemapr pipeline today (**83 codes**). Some fire
  only under an opt-in: the four `ROBOTS_*` codes need
  `check_robots = TRUE`, the eleven `PAGE_*` codes need `inspect_pages = TRUE`,
  the three `ruleset = yandex` codes need that overlay selected, and the one
  `ruleset = overlay` code needs *any* engine overlay selected. "Active"
  means an emitter exists and is reachable, not that a default call produces it.
- `validator-only` — exists in `sitemap-validator` with no sitemapr equivalent
  yet (**16 codes**); carried so the contract is complete and to guide future
  adoption. One was retired on purpose: `PROTOCOL_LASTMOD_LOOKS_GENERATED`.

`status` has **two consumers**, which is why a row's value is load-bearing
rather than documentation:

1. **Build time.** `tools/check-findings-registry.R` diffs the set of codes
   emitted as string literals in `R/` against the set marked `active`, in both
   directions. A code emitted without an `active` row fails; an `active` row with
   no emitter fails.
2. **Run time.** `findings_active_codes()` (`R/findings-registry.R`) reads the
   shipped `inst/` copy and returns the `active` rows only. That set is the
   eligibility gate for the report's passed-checks table — so flipping a code to
   `active` before its emitter exists would not merely fail the guard, it would
   advertise to users a check that ran and passed when nothing ran.

Three further values are still accepted by the guard's vocabulary but currently
have **zero rows**, retired as the features they were holding places for
shipped. They are kept so the next code registered ahead of its emitter has a
status to sit in:

- `reserved` — canonical and documented, but surfaced as a condition rather than
  a findings row. Held the `FETCH_*` codes; all three are now `active` (they are
  also still surfaced as classed conditions on scalar calls — see the Fetch
  codes above).
- `deferred-v0.2` — held the `PAGE_*` codes for the Layer E inspection epic; all
  eleven are now `active`.
- `deferred-ruleset` — held the engine-specific codes for the per-engine ruleset
  epic (ADR-009 / `sitemap-spec.md` §12); all three are now `active`. See
  [Per-engine ruleset extension (ADR-009)](#per-engine-ruleset-extension-adr-009).

---

## Open reconciliation items

Every registry row reconciles or is documented below, except these:

- **Severity levels** (`reconcile = open` on 16 rows). sitemapr defined its
  levels by what is lost and moved these codes (#80, #81); the sibling validator
  still has the old ones. sitemapr is the reference if that project is picked up again.
  Now `error`, there `warning`: `ROBOTS_DISALLOWED`, `ROBOTS_SITEMAP_DISALLOWED`,
  `PAGE_META_ROBOTS_NOINDEX`, `PAGE_XROBOTSTAG_NOINDEX`, `SITEMAP_INDEX_NESTED`.
  Now `warning`, there `error`: `PROTOCOL_LASTMOD_INVALID`, `SCHEMA_INVALID`,
  `INDEX_CYCLE_DETECTED`, `ENCODING_NOT_UTF8`. Now `info`, there `error`:
  `PROTOCOL_PRIORITY_OUT_OF_RANGE`, `PROTOCOL_CHANGEFREQ_INVALID`. Now `info`,
  there `warning`: `PROTOCOL_DUPLICATE_LOC`, `PROTOCOL_URL_EQUIVALENT`.
  `PAGE_REDIRECT_CHAIN` is now an `error`, there `info`.
  `PROTOCOL_VIDEO_FIELD_INVALID` is now a `warning` for an optional field; there
  it is always an `error`. `HREFLANG_FORMAT_INVALID` is a `warning` for the
  regions `UK`, `EU` and `UN`, which that project does not check.
- **`PROTOCOL_IMAGE_FIELD_INVALID`, `PROTOCOL_LOC_MULTIPLE`**
  (`reconcile = open`): new in sitemapr (#78); the validator has no such code.

- **`FETCH_SSRF_BLOCKED`** (`reconcile = open`; sitemapr `fatal` vs validator
  `error`). sitemapr activated the code at `fatal` (SITE-oxymkxdw, ADR-013 §3),
  its convention for a source-level abort, as for `FETCH_FAILED`,
  `FETCH_TIMEOUT` and `FETCH_BODY_CEILING_EXCEEDED`: the refused source was
  not read. The sibling validator still emits it at `error`
  (`docs/findings-metadata.tsv` there). The name and the event agree; only the
  severity differs, until the validator adopts `fatal` or sitemapr's choice is
  revisited.

### Resolved reconciliations

- **`ROBOTS_INDETERMINATE`** — sitemapr collapses the two "cannot decide"
  outcomes into ONE `info` code: robots.txt would not fetch (a
  5xx/timeout/network/TLS failure or a refused request), or the decision is
  otherwise NA. The sibling validator split this across `ROBOTS_FETCH_FAILED`
  and `ROBOTS_NOT_TESTABLE`. Per the "sitemapr names canonical" rule it adopted
  `ROBOTS_INDETERMINATE` and folded both codes into it (sitemap-validator
  PR #26, SITE-wrylygzd); the two old spellings survive only as deprecated
  aliases there, so their `validator-only` rows are dropped from the registry.
  As here, the specific cause is carried in `evidence.excerpt` (the validator
  records its raw robots outcome; PR #27) rather than in the code or the message
  text. Both ports share the name `ROBOTS_DISALLOWED`; only its level differs
  since #80.
- **`ROBOTS_SITEMAP_DISALLOWED`** — minted by sitemapr (SITE-zfggbgsj) and since
  adopted by the validator under the same spelling (PR #26, SMV-jphseemf), which
  had no document-level robots check at all before. `validator_code` now matches,
  and only the level differs since #80. Both ports also agree on evidence: the validator
  surfaces `RobotsMatcher::matching_line()` through its native binding and emits
  the same `type: value` excerpt and one-based line on this code and on
  `ROBOTS_DISALLOWED` (PR #28, SMV-syrxvtho).

- **`UNSUPPORTED_MALFORMED_GZIP` / `UNSUPPORTED_MALFORMED_ARCHIVE`** (two rows)
  ↔ validator `DECOMPRESS_FAILED` (plus `DECOMPRESS_TOO_MANY_FILES`,
  `DECOMPRESS_NOT_SITEMAP`). **Resolved → sitemapr keeps its container
  distinction on the `UNSUPPORTED_` axis and adopts the validator's failure-mode
  codes on the `DECOMPRESS_` axis (net superset, no specificity dropped).** The
  decompression layer is now implemented (gzip inflation + bounded `.tar.gz`
  extraction with the 200 MB-decompressed / 100-file ADR-003 guards), and
  `validate_sitemap()` promotes each failure mode to an active finding: a
  malformed gzip stream → `UNSUPPORTED_MALFORMED_GZIP` (the container
  distinction sitemapr keeps over the validator's single `DECOMPRESS_FAILED`), a
  malformed tar → `UNSUPPORTED_MALFORMED_ARCHIVE`, the 100-file cap →
  `DECOMPRESS_TOO_MANY_FILES`, and a non-sitemap archive member →
  `DECOMPRESS_NOT_SITEMAP`. sitemapr thus emits a superset of the validator's
  `DECOMPRESS_*` failure modes while retaining the gzip-vs-archive container
  distinction the validator collapses. The 200 MB / 50 MB byte-ceiling guards
  stay classed conditions and reconcile separately via
  `FETCH_BODY_CEILING_EXCEEDED` (see below); `DECOMPRESS_TOO_LARGE` is *not* in
  this set. The `reconcile` flag is cleared on both rows.

- **`ENCODING_BOM_DECLARATION_CONFLICT`** ↔ validator `PROTO_ENCODING_CONFLICT`
  (was: mis-paired to validator `PROTO_ENCODING_CONFLICT_STRICT`; model
  mismatch). **Resolved → sitemapr's model wins.** Both ports detect the same
  BOM-vs-XML-declaration conflict, but model it differently: sitemapr emits one
  code at `info` and *elevates its severity* to `warning` in strict
  (`findings_strict_elevations`); the validator emits *two different codes* for
  the same conflict — `PROTO_ENCODING_CONFLICT` (non-strict, `info`) and
  `PROTO_ENCODING_CONFLICT_STRICT` (strict, `warning`). sitemapr's model is
  cleaner on two axes: severity is a mode elevation on one code rather than a
  second code, and the conflict *type* is distinguished
  (`ENCODING_BOM_DECLARATION_CONFLICT` for BOM/declaration vs `ENCODING_CONFLICT`
  for HTTP-charset), which the validator overloads into a single
  `PROTO_ENCODING_CONFLICT`. Resolution: the validator drops
  `PROTO_ENCODING_CONFLICT_STRICT` and elevates the severity of
  `PROTO_ENCODING_CONFLICT` in strict instead (SMV-pkxdhqvq); no sitemapr change
  (it already works this way). Both sitemapr encoding-conflict codes therefore
  reconcile to `PROTO_ENCODING_CONFLICT` (sitemapr finer on the conflict-type
  axis). The `PROTO_BOM_DETECTED` / `PROTO_ENCODING_NOT_UTF8` extras are separate,
  already-clean concepts (carried as the `ENCODING_BOM_DETECTED` /
  `ENCODING_NOT_UTF8` validator-only rows) and need no reconciliation.
- **`FETCH_BODY_CEILING_EXCEEDED`** ↔ validator `DECOMPRESS_TOO_LARGE` (was:
  mis-paired to validator `FETCH_BODY_TOO_LARGE`). **Resolved → sitemapr name
  wins, `fatal`.** sitemapr's ceiling guards *decompressed/effective* bytes — a
  memory-safety abort against a runaway/decompression-bomb resource (ADR-003) —
  which is the same intent as the validator's `DECOMPRESS_TOO_LARGE`, not its
  `FETCH_BODY_TOO_LARGE` (raw *wire* body, a guard sitemapr deliberately retired
  when it moved to a buffered fetch with a single effective-byte backstop). The
  old alias pointed at the retired wire-body concept and was a silent mis-map.
  The two ports split their size guards on orthogonal axes — sitemapr by *surface*
  (one per-resource ceiling, at the fetch layer) and the validator by *mechanism*
  (`FETCH_BODY_TOO_LARGE` wire + `DECOMPRESS_TOO_LARGE` decompressed) — so this is
  a best-match pairing, not an identity: `FETCH_BODY_TOO_LARGE` has no sitemapr
  equivalent and is now carried `validator-only`. sitemapr keeps `fatal` (its
  convention for a source-level abort → partial result) and the fetch layer.
- **`SCHEMA_UNKNOWN_NAMESPACE`** ↔ validator `PROTO_UNSUPPORTED_NAMESPACE` (was:
  mis-paired to validator `SCHEMA_NAMESPACE_MISSING`; severity `error` vs
  `warning`). **Resolved → sitemapr name/layer win, `warning`.** sitemapr's code
  fires once per *unrecognized namespace present* in the document — the same
  event as the validator's `PROTO_UNSUPPORTED_NAMESPACE`, not the validator's
  `SCHEMA_NAMESPACE_MISSING` (which flags a *required* namespace being *absent*).
  The old alias conflated "unknown ns present" with "required ns missing" and was
  a silent mis-mapping. Severity lands on `warning`: the sitemaps protocol is
  extensible, so an uncatalogued namespace is content sitemapr could not validate
  and a search engine may ignore — advisory, not a conformance failure (parallel
  to the `HREFLANG_NONSTANDARD_CASE` reasoning). sitemapr keeps the code in the
  **schema** layer (the catalog is a schema concern); the validator renames
  `PROTO_UNSUPPORTED_NAMESPACE → SCHEMA_UNKNOWN_NAMESPACE` and moves it
  protocol → schema (SMV-pkxdhqvq). The validator's `SCHEMA_NAMESPACE_MISSING`
  (required-namespace-absent, surfaced from XSD errors) has no distinct sitemapr
  code — that condition folds into sitemapr's generic `SCHEMA_INVALID` (see the
  `missing-namespace.xml` golden row) — so it is now carried as a `validator-only`
  registry row.
- **`INDEX_CHILD_COUNT_EXCEEDED`** ↔ validator `INDEX_CHILD_LIMIT` (was: severity
  + granularity mismatch). **Resolved → sitemapr name wins, `error`.** Both codes
  fire on the *same* event — the index child cap is reached and remaining children
  are dropped/skipped from expansion — so they are a clean 1:1 pairing. Dropping
  children silently loses coverage, so `error` (not the validator's `warning`) is
  correct; the validator renames `INDEX_CHILD_LIMIT → INDEX_CHILD_COUNT_EXCEEDED`
  and bumps `warning → error`. The validator's other two child-cap codes are
  *distinct concepts*, not finer spellings of this one, and stay validator-only:
  `INDEX_TOO_MANY_CHILDREN` is a soft advisory (index references >1,000 children
  per Google's old guideline, nothing dropped) and `INDEX_TOO_MANY_INDEXES` is a
  job-level advisory (site has many index files). The `reconcile` flag is cleared;
  `INDEX_TOO_MANY_CHILDREN` is now carried as a `validator-only` registry row.
- **`HREFLANG_NONSTANDARD_CASE`** (was: sitemapr `warning` vs validator `info`).
  **Resolved → `info`** on both sides. BCP 47 (RFC 5646 §2.1.1) treats language
  tags as case-insensitive, so an off-case tag (`en-us`) is a fully valid,
  engine-honored tag — a deviation from the RECOMMENDED canonical form, not a
  conformance failure. `warning` over-stated it; `info` is the standards-faithful
  severity. sitemapr downgraded `warning → info`; the `reconcile` flag is
  cleared.

Codes that fold cleanly (documented here, no `reconcile` flag needed): the
validator's `HREFLANG_SCHEMA_INVALID` folds into sitemapr's `SCHEMA_INVALID`
(sitemapr routes hreflang structural failures through the generic schema code);
the validator's `PROTO_TEXT_SCHEME_INVALID` folds into `PROTOCOL_URL_NOT_ABSOLUTE`
(sitemapr reuses the loc codes for text sitemaps).

---

## Determinism guarantee

The same input, same schema-catalog version, and same mode must produce an
identical finding set across repeated calls. This is asserted in the test
suite by running each fixture through the pipeline twice and diffing the
result (SPEC §29.3).

Code ordering within the findings tibble is: `layer` order (per the layer
vocabulary above), then `severity` descending (`fatal` first), then
`subject_ref` lexicographically, then `code`. This ordering is stable and
part of the contract.
