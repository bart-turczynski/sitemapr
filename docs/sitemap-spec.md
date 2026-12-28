# Sitemap domain spec (library-scoped)

The single reference for **what a sitemap is and how `sitemapr` must treat every
part of it**. Where `docs/PRD.md` says *why* we build this and
`docs/architecture.md` says *how the code is layered*, this file says *what the
domain rules are* — the protocol truth, field semantics, extension schemas,
limit model, classification rules, and the validation checks that follow.

It distills three sources, reconciled (see `docs/references.md` for URLs):
1. **sitemaps.org** protocol + FAQ — the baseline of record.
2. **Google** Search Central + **Bing** Webmaster guidance — layered on top as
   warnings/info, never hard errors (except where they restate a protocol limit).
3. The sibling **`sitemap-validator` SPEC.md** — domain logic, stripped of its
   web-service scope.

This framing describes the **§1–§11 baseline**. **§12** extends it under
`docs/decisions/ADR-009-per-engine-validation-profiles.md` with opt-in per-engine
rulesets (adding **Yandex**, plus per-cell provenance) that, under an explicitly
selected `sitemap_ruleset`, may carry engine-specific *validity* rules — not only
warnings/info.

**Relationship to sibling SPEC numbering.** Section references like *(SPEC §19)*
point at the sibling `sitemap-validator/SPEC.md` so a reader can trace a rule to
its origin. They are citations, not a dependency — this file is now the
authority for the library.

**Cross-references, not duplication.** The A–F layer model lives in
`architecture.md` §3; the XSD/mixed-profile design in `architecture.md` §6; the
findings tibble columns, layer vocabulary, `subject_ref` scheme, and stable code
taxonomy in `docs/findings-contract.md`. This spec references them and adds the
domain rules they assume.

> **Status: accepted.** The open decisions (a–e, §11) were resolved on
> 2026-06-28; ADR-003 §3 and `findings-contract.md` are amended to match. New
> finding codes introduced here are landed in `findings-contract.md` in the same
> change set.

---

## 1. Source types and formats

`sitemapr` accepts and classifies (SPEC §9):

| Form | Notes |
|---|---|
| XML `<urlset>` | Core sitemap; optional extension namespaces (§5) |
| XML `<sitemapindex>` | Index of child sitemaps; expanded per §8 |
| Plain text | One URL per line, UTF-8, no markup; **never parsed as XML** (§7.2) |
| gzip (`.xml.gz`, `.txt.gz`) | Transparently decompressed, then classified by inner bytes |
| local `.tar.gz` archive | Bounded extraction (`architecture.md` §9); members classified individually |

**RSS 2.0 / Atom** are accepted *formats* at the sitemaps.org and Bing level
(Bing accepts XML, RSS 2.0, Atom 0.3 and 1.0, Text). They ARE parsed: a feed
(RSS 2.0 / Atom 0.3 / Atom 1.0) is read into the faithful row schema, one row
per item/entry, both as a top-level source and as a sitemap-index child. An RSS
`<pubDate>` is read and checked as an RFC 822 date (with a two- or four-digit
year), an Atom date as a W3C date. Only an
UNRECOGNIZED feed dialect (a `<feed>` in a non-Atom namespace) is recorded as
`UNSUPPORTED_FEED`, not parsed.

Classification is by **bytes + structure, never by filename or `Content-Type`
alone** (§7.2, SPEC §11.4). Unsupported inputs yield **typed findings**, never
generic failures (HTML-at-sitemap-URL, malformed gzip, unsupported archive
layout, unsupported root element, unsupported namespace).

---

## 2. Limit model (three axes)

Limits fall on three distinct axes that were previously conflated. Separating
them is the core design decision of this spec. All limits are **configurable**
(args → `getOption("sitemapr.*")`); none is hardcoded (ADR-003 §3).

### Axis 1 — per-resource size

The crucial distinction the sibling SPEC encoded but our early design blurred:
there are **two different 50 MB rules** (SPEC §19 vs §11.3/§28).

| Bound | Value | Kind | On hit |
|---|---|---|---|
| Sitemap / index **uncompressed** size | **50 MB** (52,428,800 bytes) | **soft** — protocol conformance | finding `PROTOCOL_SIZE_EXCEEDED` (`error`); **keep reading** so other findings still surface |
| Per-resource **safety ceiling** (effective decompressed bytes) | **500 MB**, configurable | **hard** — resource safety | finding `FETCH_BODY_CEILING_EXCEEDED` (`fatal`); stop reading this source, return a **partial** result |

Both bounds are measured on **uncompressed/decompressed bytes**, not on-wire
bytes. The 50 MB protocol limit is a property of the *uncompressed* content
(sitemaps.org FAQ: the cap "applies whether compressed or not — measured
uncompressed"), so a small gzip that inflates past 50 MB still violates it. The
500 MB ceiling likewise guards decompressed/effective bytes — the thing that
actually occupies memory and that a gzip bomb inflates.

- The **50 MB uncompressed** rule is the sitemaps.org/Google/Bing protocol limit.
  It is a *property of the content being validated*, so it is a non-fatal Layer D
  **finding**, not a fetch abort. This is the behavior the sibling SPEC §19
  already had.
- The **500 MB ceiling** replaces the sibling SPEC's hard on-wire abort
  (§11.3/§28 "50 MB compressed on-wire" + §11.5 "discard truncated, mark
  failed"). Those carried **abuse-control framing** (§27 archive-bomb defense)
  that, per the threat-model discussion, "largely evaporates for a no-network
  CRAN library": users fetch their *own* sitemaps, so a passive oversize attack
  is a self-inflicted edge case. We therefore keep a *generous* hard ceiling
  purely as a memory backstop and let the protocol finding do the validating.

**Decision (a):** the ceiling is measured on **decompressed/effective bytes**.
This folds the sibling SPEC's split 50-MB-compressed / 200-MB-decompressed pair
into one configurable knob (default 500 MB) on the thing that occupies memory.

**Decision (b):** local `.tar.gz` extraction keeps its own **200 MB** decompressed
cap (`architecture.md` §9), tighter than the 500 MB single-resource ceiling — a
multi-file local archive is a different bomb surface than one fetched body. It is
exposed through the same configurable knob family; the asymmetry is intentional.

### Axis 2 — per-resource counts

All **soft** (protocol/extension conformance findings; reading continues):

| Count | Limit | Source | Finding code |
|---|---|---|---|
| URL entries per sitemap | 50,000 | sitemaps.org / Google / Bing | `PROTOCOL_URL_COUNT_EXCEEDED` |
| Child sitemaps per index | 50,000 | sitemaps.org / Google / Bing | `INDEX_CHILD_COUNT_EXCEEDED` |
| `<loc>` length | < 2,048 chars | sitemaps.org | `PROTOCOL_URL_TOO_LONG` (XML) / `PROTOCOL_TEXT_URL_TOO_LONG` (text) |
| `<image:image>` per `<url>` | 1,000 | Google | `PROTOCOL_IMAGE_COUNT_EXCEEDED` |
| `<news:news>` per file | 1,000 | Google | `PROTOCOL_NEWS_COUNT_EXCEEDED` |
| `<video:tag>` per video | 32 | Google | covered by `PROTOCOL_VIDEO_FIELD_INVALID` |

### Axis 3 — aggregate traversal

When an index is "uncollapsed," the protocol's theoretical maximum is enormous:
50,000 sitemaps × 50,000 URLs = **2.5 billion URLs per index**, and ~2.5 trillion
per domain across multiple indexes (Bing states these figures explicitly). The
per-resource ceiling (Axis 1) must **not** be inflated to this — that would let a
single resource consume the whole corpus.

Instead, aggregate scale is bounded at the **traversal layer** by *streaming*:
child sitemaps are processed one at a time into a running findings accumulator,
never materialized together. On top of that sits a configurable **traversal
budget** (max child sitemaps / max total URLs per call); crossing it yields a
**partial result + finding**, consistent with Axis 1's graceful degradation.

Crossing a budget is caller-configured truncation, **not** a document defect, so
the finding is `info` at `subject_type = "report"` — the same shape as the other
truncation codes — and is **not** anchored to whichever child happened to be in
hand when the budget ran out. That child travels as `evidence`.

| Bound | Value | Kind |
|---|---|---|
| Sitemap-index recursion depth | 3 | hard — `INDEX_DEPTH_EXCEEDED` |
| Submitted-list input size | 10 | hard — input-layer cap |
| Aggregate traversal budget (sitemaps requested / total URLs) | 50,000 / 25,000,000 | soft — `INDEX_TOTAL_SITEMAPS_EXCEEDED` / `INDEX_TOTAL_URLS_EXCEEDED` |

> The aggregate budget is **enforced** (`max_total_sitemaps` /
> `max_total_urls`) over the whole call, from a site root over all that discovery
> finds: the sitemap count is checked before one more is requested, whether it
> will answer or not, and the URL budget leaves a breaching leaf out **whole**
> rather than partially, keeping the partial result internally consistent. The 2.5 B/2.5 T corpus figure is recorded as the known
> upper bound that will eventually force URL storage to spill to disk rather
> than stay in memory (a later-segment concern).

### Transport limits (not a content axis)

| Limit | Default | Source |
|---|---|---|
| Request timeout | 30 s | ADR-003 |
| Max redirect hops | 20; an error above 10, where Google stops | ADR-003 §3 |
| Max redirect hops, robots.txt | 5 | RFC 9309 §2.3.1.2 |

SSRF guard runs on the initial URL **and every redirect hop** (ADR-003 §2). A
`data:` or `file:` URI appearing as a `<loc>` is a **protocol-layer finding and
is never fetched** (SPEC §11.2 leaked rule).

---

## 3. XML classification (Layer B)

Root classification happens **before** schema-profile selection (SPEC §13):

- Supported roots: `urlset`, `sitemapindex`. Any other root → `UNSUPPORTED_ROOT`.
- Profile selection considers **both root kind and namespace set** —
  namespace-only matching is insufficient.
- Namespace collection captures: default namespace, prefixed declarations, the
  root-element namespace, and which **supported extension namespaces are present
  vs actually used** (used-prefix scan runs on the parsed tree).
- HTML-at-a-sitemap-URL and unknown formats are decided at Layer B by byte
  sniffing (§1), emitting `UNSUPPORTED_HTML_MASQUERADE` / `UNSUPPORTED_ROOT`.

Encoding-conflict resolution priority (SPEC §11.6), high → low:
**(1) BOM → (2) XML declaration `encoding=` → (3) HTTP `Content-Type` charset →
(4) default UTF-8.** Any two-signal conflict emits `ENCODING_CONFLICT` (`info`)
naming the conflicting signals and the chosen resolution; the **BOM-vs-XML-decl**
pair — and only that pair — elevates to `warning` in strict mode
(`ENCODING_BOM_DECLARATION_CONFLICT`).

XML is read in the encoding this order gives. The parser is told of a BOM's
encoding, because libxml2 2.9 lets the declaration win over it (RFC 7303 §3.2
says the BOM does). It is told of an HTTP charset of UTF-8 where the bytes are
valid UTF-8, also against the declaration: two of the three agree. It is told of
any other only where the bytes are not valid UTF-8 and there is no declaration:
some servers put one charset on every file, and a UTF-8 sitemap without a
declaration keeps its addresses.

Conflict resolution is a separate question from CONFORMANCE. Whatever the
signals resolve to, the protocol requires the file itself to be UTF-8 (§12.5
baseline, from §2/§4/§7), so the first signal in that same priority order that
names a non-UTF-8 encoding emits `ENCODING_NOT_UTF8` (`warning`; where that is
only the HTTP header, the message says that the file is not served as UTF-8, not
that it isn't UTF-8) — and a leading
mark of any kind emits `ENCODING_BOM_DETECTED` (`info`), which is a fact rather
than a fault: a UTF-8 BOM is tolerated (§12.5). A UTF-16 document declared as
`encoding="UTF-16"` is thus fully self-consistent (no conflict) and still
non-conformant (`ENCODING_NOT_UTF8`). Reading a document successfully is not the
same as the document being conformant: sitemapr parses UTF-16 correctly and
reports it anyway.

---

## 4. Core field semantics

Required vs optional (sitemaps.org):

- **`<urlset>`**: required `<url>` → required `<loc>`; optional `<lastmod>`,
  `<changefreq>`, `<priority>`.
- **`<sitemapindex>`**: required `<sitemap>` → required `<loc>`; optional
  `<lastmod>`.

| Field | Rule | Invalid → |
|---|---|---|
| `<loc>` | Absolute `http`/`https`, host present, < 2,048 chars, RFC-3986/3987, entity-escaped (`& ' " < >`). Same host + same-or-lower directory as the sitemap's own URL (scope). | `PROTOCOL_LOC_MISSING`, `PROTOCOL_LOC_MULTIPLE`, `PROTOCOL_URL_NOT_ABSOLUTE`, `PROTOCOL_URL_NO_HOST`, `PROTOCOL_URL_BAD_PORT`, `PROTOCOL_URL_OUT_OF_SCOPE`, `PROTOCOL_URL_INVALID_ESCAPE`, `PROTOCOL_URL_TOO_LONG` |
| `<lastmod>` | One of the six [W3C forms](https://www.w3.org/TR/NOTE-datetime), and no other: `YYYY`, `YYYY-MM`, `YYYY-MM-DD`, or a full date with `Thh:mm`, `Thh:mm:ss` or `Thh:mm:ss.s` and a zone (`Z` or `+hh:mm`). | `PROTOCOL_LASTMOD_INVALID` (`warning`); date-only → `PROTOCOL_LASTMOD_DATE_ONLY` (strict-only `info`) |
| `<changefreq>` | Enum: `always hourly daily weekly monthly yearly never`. | `PROTOCOL_CHANGEFREQ_INVALID` (`info`) |
| `<priority>` | Decimal in **[0.0, 1.0]** inclusive; default 0.5. | `PROTOCOL_PRIORITY_OUT_OF_RANGE` (`info`; `warning` under `yandex`) |

`read_sitemap()` exposes `lastmod` as real **POSIXct** so callers filter with
dplyr rather than bespoke args (`architecture.md` §7; PRD §4). A part a date
leaves out is read as the first one: `2024` is 2024-01-01 at midnight UTC.

The official XSD is narrower than the W3C note: it refuses `YYYY`, `YYYY-MM` and
a time without seconds. Such a date is read and gets no
`PROTOCOL_LASTMOD_INVALID`, but does get `SCHEMA_INVALID`, whose message says that
the date is valid in the W3C format and what the schema wants. A year or a month
alone is also `PROTOCOL_LASTMOD_DATE_ONLY` in strict mode.

### 4.1 `lastmod` quality heuristics (Bing-driven) — corpus-level findings

Bing treats `<lastmod>` as a **key recrawl signal** and **disregards it** when
the dates look dishonest. These are **corpus-level** findings — they require
scanning *all* entries, not one — a category distinct from per-entry checks:

| Heuristic | Severity | Code |
|---|---|---|
| All / a high proportion of `<lastmod>` values identical | `warning` | `PROTOCOL_LASTMOD_ALL_IDENTICAL` |
| `<lastmod>` ≈ sitemap fetch/generation time across URLs | not checked: the result would depend on when the call ran | `PROTOCOL_LASTMOD_LOOKS_GENERATED` (`validator-only`) |

Date-only `lastmod` (already `PROTOCOL_LASTMOD_DATE_ONLY`) is reinforced by
Bing's "include date *and* time" recommendation.

### 4.2 Google / Bing divergence (warn, never error)

| Field | sitemaps.org | Google | Bing | `sitemapr` treatment |
|---|---|---|---|---|
| `changefreq` | hint | **ignored** | **ignored** | valid value → no finding; never reward presence/absence; at most `info` that engines ignore it |
| `priority` | hint (intra-site) | **ignored** | **ignored** | same |
| `lastmod` | even approximate helps | used **only if verifiably accurate** | **key signal; disregarded if dishonest** | parse + validate format; quality heuristics §4.1 |

---

## 5. Extensions

Each extension namespace URI is **version-pinned and must match literally** (the
schema catalog looks each one up as it is — `architecture.md` §6). Do **not**
normalize versions.

| Extension | Namespace URI |
|---|---|
| Image | `http://www.google.com/schemas/sitemap-image/1.1` |
| News | `http://www.google.com/schemas/sitemap-news/0.9` |
| Video | `http://www.google.com/schemas/sitemap-video/1.1` |
| Hreflang | `http://www.w3.org/1999/xhtml` (the `xhtml:link` element) |

**Combining** (Google): declare each as a prefixed `xmlns` on `<urlset>`;
extension blocks nest inside `<url>` after `<loc>`; **order among the sibling
extension blocks is irrelevant** (a `<video:video>` may precede an
`<image:image>`, etc.); file-size / URL-count limits (§2) still apply. This does
**not** relax child order *inside* an extension block — see §5.1.

### 5.1 Image
- `<url>` → `<image:image>` (≤ 1,000 per `<url>`) → required `<image:loc>`, an
  absolute `http`/`https` URL (`PROTOCOL_IMAGE_FIELD_INVALID`).
- `<image:loc>` may be a different host (must be Search-Console-verified +
  robots-crawlable — not something the library can check; informational).
- **Child order is significant.** Google's canonical image XSD models
  `<image:image>` as an `xsd:sequence` — `loc → caption → geo_location → title →
  license` — so a document that reorders the optional children (e.g. `<title>`
  before `<caption>`) is `SCHEMA_INVALID`, even though every element name is
  legal. Verified against the live upstream schema
  (`https://www.google.com/schemas/sitemap-image/1.1/sitemap-image.xsd`) by the
  parity oracle (`data-raw/schemas/check-parity.R`).
  - **Cross-port divergence (SITE-ibeevjwt):** sitemap-validator's imported
    `corpus/xml/valid-image.xml` fixture orders `<title>` before `<caption>` and
    its port accepts it. Per Google's canonical `sequence` that ordering is
    invalid, so **sitemapr is canonical**: it classifies the fixture
    `SCHEMA_INVALID`, and the shared golden (`corpus-golden.tsv`) records that.
    The validator port and its (misnamed) fixture are the stale side and should
    be aligned there; sitemapr's schema is unchanged.

### 5.2 News (recency-sensitive)
- `<url>` → `<news:news>` (≤ 1,000 per file) with required:
  - `<news:publication>` → `<news:name>` + `<news:language>` (ISO 639 2–3 letter;
    exceptions `zh-cn`, `zh-tw`).
  - `<news:publication_date>` (W3C date with at least a day: Google lists the
    complete date and the three forms with a time, not a year or a month alone,
    which `<lastmod>` may be).
  - `<news:title>` (headline only).
- A missing or blank required child is `PROTOCOL_NEWS_FIELD_INVALID`.
- **Recency window: articles from the last 2 days only** — older entries should
  be dropped. sitemapr has no finding for them: it would depend on the day of
  the check.
- **Accept-but-ignore** deprecated elements (`news:access`, `news:genres`,
  `news:keywords`, `news:stock_tickers`) rather than reject.

### 5.3 Video
- `<url>` → `<video:video>` (multiple allowed). Required children:
  `<video:thumbnail_loc>`, `<video:title>`, `<video:description>` (≤ 2,048 chars),
  and **at least one of** `<video:content_loc>` / `<video:player_loc>`. A missing
  or blank one is `PROTOCOL_VIDEO_FIELD_INVALID`.
- The three addresses must be absolute URLs with a host. All files "must be
  accessible on a supported protocol: HTTP and FTP", so `ftp` is fine here and
  not in `<image:loc>`. `content_loc` and `player_loc` "must not be the same as"
  the page's `<loc>`.
- Bounded optionals: `<video:duration>` integer **1–28800** s; `<video:rating>`
  float **0.0–5.0**; `<video:tag>` ≤ **32** per video; enum-like
  `family_friendly`/`requires_subscription`/`live` ∈ {`yes`,`no`}, where Google's
  schema takes `Yes`/`YES` and `No`/`NO` too; `uploader` ≤ **255** chars;
  `restriction`/`platform` require a `relationship="allow|deny"` attribute.
- The full video page defines more optional fields (`category`, `gallery_loc`,
  structured `tvshow`/`id`); treat the set above as the common core
  and accept-but-ignore the long tail.
- Concrete violations are reported under `PROTOCOL_VIDEO_FIELD_INVALID`.

### 5.4 Hreflang (`xhtml:link`) — sitemap context only (v1)
Schema layer allows the element + attribute presence + the token *family* via a
custom pattern; the **semantic** layer enforces the rest (SPEC §17.5):

- Element `xhtml:link`; `rel="alternate"`, `hreflang`, `href` all present;
  `href` absolute (relative → `HREFLANG_HREF_RELATIVE`, a `warning` in strict
  mode and nothing in non-strict), with
  `http`/`https` and a host ("fully-qualified, including the transport method").
  A link with `media` and no `hreflang` names the page for small screens and is
  no hreflang link.
- **Token format** (`HREFLANG_FORMAT_INVALID`): accept `lang`, `lang-REGION`,
  `lang-Script`, `lang-Script-REGION`, and `x-default`. Reject empty,
  whitespace-padded, underscore-separated (`en_US`), bad separators (`en--US`),
  arbitrary tokens (`english`). Lang = ISO 639-1; region = ISO 3166-1 alpha-2,
  both by shape only, as no code list is shipped. The regions `UK`, `EU` and `UN`
  are a `warning`: Google "ignores that part of the annotation".
- **Casing** is for reporting only: "the `hreflang` value is case-insensitive"
  (Google). Convention: lang lowercase, Script Title-case, REGION UPPERCASE,
  `x-default` lowercase. Normalize internally for comparison but **preserve and
  report the original** value; note deviations. `US` alone is a language in
  capitals, not a region.
- **`x-default`** is first-class, recommended, subject to reciprocity; reject
  `x_default`/padded; flag duplicate `x-default` in one set.
- **Self-reference + reciprocity** (Google): each `<url>` should list every
  alternate including itself; non-reciprocal annotations are ignored by engines.
  Full cross-URL reciprocity clustering is **v2+**, but the v1 data model must be
  able to support it without migration.
- Within a single `<url>`: report duplicate hreflang→same href, duplicate
  hreflang→different href, multiple `x-default`, missing required attrs.

**Decision (c): canonical hreflang code set — 8 codes, all `layer = "protocol"`.**
The sibling SPEC §17.9 set and the original `findings-contract.md` set were each
missing checks the other had; the canonical set is their superset, because
`XDEFAULT_INVALID` (malformed) and `XDEFAULT_MISSING` (absent) — and the
attribute codes — are genuinely different checks:

| Code | Catches |
|---|---|
| `HREFLANG_FORMAT_INVALID` | token not in the accepted family (empty, arbitrary `english`), or a region that is no country (`UK`, `EU`, `UN`; `warning`) |
| `HREFLANG_SEPARATOR_INVALID` | wrong separator/structure (`en_US`, `en--US`) |
| `HREFLANG_NONSTANDARD_CASE` | casing off (lang or `x-default` not lowercase / Script not Title / REGION not UPPER); value preserved |
| `HREFLANG_DUPLICATE` | same hreflang token repeated within one `<url>` |
| `HREFLANG_XDEFAULT_INVALID` | `x-default` present but malformed (`x_default`, padded) or duplicated |
| `HREFLANG_XDEFAULT_MISSING` | `x-default` absent when other alternates are present |
| `HREFLANG_LINK_ATTR_INVALID` | missing/invalid required attribute (`rel` absent or ≠ `alternate`, `hreflang`/`href` absent, `href` without http(s) or a host) |
| `HREFLANG_HREF_RELATIVE` | `href` is relative (strict-only `warning`; non-strict continues) |

The SPEC's `HREFLANG_SCHEMA_INVALID` is **dropped**: schema-layer (XSD)
structural failures of an `xhtml:link` surface under the generic `SCHEMA_INVALID`
code with `layer = "schema"`, preserving the schema-vs-protocol layer split
(`architecture.md` §3; SPEC §17.5). All eight codes above are semantic
(`layer = "protocol"`).

---

## 6. Schema validation (Layer C) — pointer

Real XSD 1.0 validation is mandatory for XML (text uses protocol validation
only). The bundled-catalog + runtime-generated mixed-profile design, how the
schema files are loaded, and the XXE-off mandate are specified in
`architecture.md` §6 (and ADR-001 for the no-XSD-1.1 decision). Required initial
assets: core sitemap, sitemap index, image, news, video, hreflang (all six).

Both modes run XSD and then the protocol rules, and report a schema violation at
the same level: `warning`, or `info` for a bad `changefreq` or `priority` value
(`findings-contract.md` "Severity levels").

---

## 7. Protocol/semantic validation beyond XSD (Layer D)

Rules XSD 1.0 cannot express (SPEC §19):

1. **Counts/sizes** — Axis 1 & 2 (§2): URL count > 50,000, uncompressed size
   > 50 MB, `<loc>` length, per-extension caps.
2. **Duplicate / equivalent `<loc>`** — a **sitemapr lint**, not a protocol
   rule (sitemaps.org is silent on duplicates and on URL comparison; ADR-005).
   Two tiers by confidence, both `info`: byte-identical repeats →
   `PROTOCOL_DUPLICATE_LOC`; non-identical raw forms that share the
   same URL key → `PROTOCOL_URL_EQUIVALENT` (names the resolved URL).
   `<loc>` identity follows the WHATWG URL standard with RFC 3986
   percent-triplet normalization (ADR-005 amendment, 2026-12-16). The
   canonical key is `sitemapr`-owned (assembled from `rurl` components, *not*
   `rurl::clean_url` — `architecture.md` §5).
3. **Field rules** — `lastmod` / `changefreq` / `priority` (§4); must run
   **independently in non-strict** where XSD may not have run.
4. **URL rules** — absolute http/https, host present, scope (same host +
   same-or-lower directory), malformed percent-escapes
   (`PROTOCOL_URL_INVALID_ESCAPE`); `data:`/`file:` `<loc>` never fetched;
   cross-domain host-mismatch detection for both `urlset` and `sitemapindex`
   (SPEC ROADMAP `S05-PROTO-XML`).
5. **URL encoding conformance** — sitemaps.org mandates URLs be "URL-escaped"
   and follow RFC-3986 (URIs) / RFC-3987 (IRIs). A `<loc>` whose canonical form
   differs from its raw bytes → `PROTOCOL_URL_NOT_ESCAPED` (`info` for a valid
   IRI whose URI form crawlers fetch; `warning` for characters illegal in both a
   URI and an IRI). ADR-005.
6. **Document encoding/escaping** — XML entity escaping (Layer C), BOM handling,
   UTF-8 / encoding conflicts (§3).

### 7.2 Text sitemaps (dedicated path, never XML — SPEC §18)
- Non-empty; split on `\n` / `\r\n` / `\r`.
- Each line: a URL, with the rules of a `<loc>` in an XML sitemap: scheme
  `http`/`https`, parseable, host present, < 2,048 chars, percent-escaped, within
  the sitemap's scope (§12.2), and listed once. No source quoted in §12.9 exempts
  text files from a rule for addresses.
- So a text sitemap gets the same findings on its addresses whether it is
  checked directly or listed by an index (#138). Checked directly, a finding
  points to its line (`#line:<n>`), and a long address is
  `PROTOCOL_TEXT_URL_TOO_LONG` instead of `PROTOCOL_URL_TOO_LONG`. Yandex's
  limit on the data in a tag (§12.7) is not checked directly: the file has none.
- Blank lines: silently skipped in non-strict; in **strict** each emits an `info`
  with its (1-based) line number and processing continues.
- Invalid lines reported individually with line number + excerpt **truncated to
  200 chars** (vs 500 for XML evidence — `findings-contract.md`).

---

## 8. Sitemap-index expansion

For `<sitemapindex>` (SPEC §20): validate the index, extract child `<loc>`s,
dedupe children, **detect cycles**, record depth, enforce depth + count caps,
preserve parent→child provenance.

- **Cycle detection** catches self-reference and cross-index loops (A→B→A), also
  through a redirect → `INDEX_CYCLE_DETECTED`. Only an index that leads back to
  the one that lists it is a cycle.
- **A sitemap that is listed twice** below one index, under one address or under
  another that redirects to it, is read once. Nothing is lost, so that is no
  finding: the second row of the tree has the reason `already-read`. One address
  twice in the same index is merged without a word.
- **Index nesting** (`sitemapindex` child of a `sitemapindex`) is **forbidden by
  sitemaps.org**, and Google says it doesn't support it. On encountering it: emit
  `SITEMAP_INDEX_NESTED` (`error`) on the child, **still expand** it and enforce
  caps, and record the nesting in provenance.
- Findings on a parent index vs its children stay distinguishable via
  `subject_ref` (`findings-contract.md`).

---

## 9. Discovery (Layer note)

From a bare-domain / site-root entrypoint, candidate order (SPEC §10):
robots.txt `Sitemap:` directives → generic guessed paths → CMS-oriented guesses
→ dedupe + classify. robots.txt `Sitemap:` discovery is **enabled** (ADR-006,
default `use_robots = TRUE`); the guessed-path catalog is also enabled by default
(`use_known_paths = TRUE`). robots *rule application* (`Disallow`/`Allow`)
remains out of scope (ADR-002). Directives take precedence over catalog guesses
on dedupe. A directive's value ends at a `#`, which starts a comment (RFC 9309
§2.2). A robots.txt can name any number of sitemaps (Google: "no limit"), so
the aggregate budget (§8) is what bounds them. A sitemap that discovery meets
twice, through a redirect or as the child of an index, is read once
(`R/site-register.R`). A caller-supplied `robots_txt` text replaces the
robots.txt fetch;
its directives are then fetched and classified like a fetched file's.
`audit_sitemap(from = "root")` turns discovery into findings (ADR-012): a
declared sitemap that fails is a finding, and a guessed path is audited only
when its body is a recognized sitemap format, so a soft-404 HTML page at a
guessed path is no more a finding than a 404.

Generic guess catalog (≥): `/sitemap.xml`, `/sitemap_index.xml`,
`/sitemap-index.xml`, `/sitemap.xml.gz`, `/sitemap.txt`, `/sitemap/index.xml`,
`/sitemaps.xml`, `/news-sitemap.xml`, `/sitemap-news.xml`. `/sitemap/` is
**deliberately excluded** from guesses (HTML/redirect noise) but **must** be
attempted if it appears as a robots `Sitemap:` directive.

CMS catalog: only **WordPress** (`/wp-sitemap.xml`) and **Shopify**
(`/sitemap.xml`) are settled (SPEC §31.3 open; ROADMAP confirms these two).

A guessed path returning **404 is a rejected candidate** (reason `not-found`),
**not** a validation error. Discovery distinguishes
submitted / discovered / guessed / accepted / rejected.

---

## 10. Findings taxonomy — delta to `findings-contract.md`

The column contract, layer vocabulary, severities (`fatal`/`error`/`warning`/
`info`), `subject_ref` scheme, strict/non-strict model, determinism guarantee,
and stable-code policy are defined in `docs/findings-contract.md` and are
**authoritative** — this spec does not restate them.

Codes this spec introduces or changes (to be applied in a `findings-contract.md`
amendment alongside the ADR-003 update):

| Code | Layer | Severity | Why new |
|---|---|---|---|
| `PROTOCOL_SIZE_EXCEEDED` | protocol | error | 50 MB uncompressed had no code; the soft half of the two-limit split |
| `FETCH_BODY_CEILING_EXCEEDED` | fetch | fatal | 500 MB safety ceiling; first `FETCH_*` code (none existed) |
| `PROTOCOL_NEWS_COUNT_EXCEEDED` | protocol | error | 1,000 `<news:news>`/file cap |
| `PROTOCOL_URL_TOO_LONG` | protocol | warning | 2,048-char `<loc>` in XML (text variant already exists) |
| `PROTOCOL_LASTMOD_ALL_IDENTICAL` | protocol | warning | Bing lastmod-honesty heuristic (corpus-level) |
| `PROTOCOL_LASTMOD_LOOKS_GENERATED` | protocol | info | Bing lastmod-honesty heuristic (corpus-level); not checked by sitemapr since 2026-12-24 (§4.1) |
| `HREFLANG_XDEFAULT_INVALID`, `HREFLANG_LINK_ATTR_INVALID` | protocol | error | added to the canonical hreflang set (§5.4); `HREFLANG_SCHEMA_INVALID` dropped |
| `HREFLANG_NONSTANDARD_CASE` | protocol | info | off-canonical casing (BCP 47 §2.1.1: tags are case-insensitive → advisory, not a conformance failure) |

The `LASTMOD` heuristics introduce a **corpus-level** finding category
(scanning all entries of one sitemap), distinct from per-entry checks — worth a
note in the contract's subject-type discussion (`subject_type = "document"`).

---

## 11. Decisions (resolved 2026-06-28)

| # | Decision | Resolution |
|---|---|---|
| a | Ceiling on decompressed vs on-wire bytes (§2 Axis 1) | **decompressed/effective bytes**; 50 MB protocol limit also measured uncompressed |
| b | Archive decompressed cap vs 500 MB resource ceiling (§2 Axis 1) | **keep archives at 200 MB** (tighter); same configurable knob family; asymmetry intentional |
| c | Hreflang finding-code set (§5.4) | **8-code canonical set**; `HREFLANG_SCHEMA_INVALID` dropped in favor of generic `SCHEMA_INVALID` |
| d | Aggregate traversal budget (§2 Axis 3) | **enforced**, 50,000 sitemaps and 25,000,000 URLs by default |
| e | CMS discovery catalog beyond WP + Shopify (§9) | **WP + Shopify only** for v1; rest tracked as open upstream (SPEC §31.3) |

These are reflected in **ADR-003** (Axis 1 replaces the single "Max on-wire body
50 MB" row + the `sitemapr_truncated` paragraph) and **`findings-contract.md`**
(the §10 codes). The remaining open item is purely upstream: the CMS catalog (e)
is unsettled in the sibling project, not in `sitemapr`.

---

## 12. Per-engine sitemap rulesets (ADR-009 extension)

> **Status: extension — 2026-07-16, governed by
> `docs/decisions/ADR-009-per-engine-validation-profiles.md`.** §1–§11 (accepted
> 2026-06-28) are the baseline of record and are **unchanged**. This section is
> **additive**: it layers per-engine rules on top of them in ADR-009's
> vocabulary and does not restate baseline mechanics. Primary-source URLs are
> cited inline. Most durable `docs/references.md` rows already exist (Google
> build-sitemap / large-sitemaps; Bing Jul-2025 post); the rows still to be added
> in the follow-up references slice are the **Yandex** Webmaster sitemap +
> error-dictionary + download pages, the **Bing 2016** size announcement, the
> **GSC sitemap report** page, and the anonymous-ping deprecation notes (Google
> 2023, Bing 2022). Finding-registry changes land in the follow-up findings
> slice, not here.
>
> **Rechecked 2026-12-24 (#79):** every `documented` cell in §12.2–§12.7 was read
> again on the engine's live page. Page, quote and date are in §12.9.

### 12.0 Scope, vocabulary, and provenance

Validation context is a set of **independent axes** (ADR-009 §1), not one
`profile` scalar — and `profile` stays reserved for the XSD schema-profile sense
(§3, §5, §6). The engine axis is **`sitemap_ruleset`**: baseline `sitemaps.org`
plus the overlays `google`, `bing`, `yandex`. `sitemapr` owns this value set; it
is extensible.

Every rule cell below carries exactly **one** provenance tag (ADR-009 §0):

- **Executable** — may drive a per-engine verdict: `documented` (quoted from the
  engine's current primary source), `inherited_protocol` (explicitly inherited
  from the sitemaps.org baseline in §1–§8), `application_choice` (a named
  `sitemapr` product decision).
- **Diagnostic only** — softens/annotates, **never** a verdict: `inferred`,
  `documentation_gap`, `documentation_conflict`, `advisory`.

A diagnostic-tagged cell MUST NOT produce a hard validity failure under its
ruleset; at most it yields a softened finding. The baseline protocol checks
(§1–§8) are the executable substrate: an overlay either inherits a rule
(`inherited_protocol`), overrides it with the engine's own current rule
(`documented`), or applies a named product decision (`application_choice`).

**Atomicity (one fact, one tag).** Each provenance cell carries **exactly one**
tag for **one atomic fact**. A rule that decomposes into several facts (e.g. a
*documented* fetch-error category plus an *absent* per-status table) is split so
each fact is stated separately with its own single tag; the enforced/executable
fact is the cell's tag, and any accompanying gap/deprecation is stated as prose
context or in the post-table notes, never as a second provenance tag competing in
the same cell.

**Tester provenance is not `documented`.** ADR-009's source-precedence rule says
*current* guidance supersedes *historical* guidance; it does **not** say empirical
tester behavior supersedes current documentation or counts as `documented`
(`documented` = quoted from primary documentation, and **there is no eighth
`documented (tester)` tag**). Where the Yandex file-analysis tool is the evidence,
the atomic claims are tagged thus:

- an officially stated Yandex fact → `documented`;
- a baseline behavior the tester merely confirms (BOM, raw IRI/IDN) → `inherited_protocol`;
- a chosen executable interpretation the probe resolved but the docs do not state
  atomically (decoded length, whole-URL vs path, treating ~1,024 as operative over
  the requirements-page 2,048) → **`application_choice`** (the ADR-legal way to make
  tester-grounded evidence executable);
- a purely tool-observed, non-normative behavior (the soft raw-byte
  guard on `<loc>`) → `advisory` (diagnostic, never a hard verdict).

**Source precedence** (ADR-009 §0): current guidance supersedes historical;
historical values (Bing 2008 10 MB, 2009 XML-only) support only historical
claims, never a current cell. **`mode`** (strict/non-strict) affects
presentation, severity, and filtering only — never facts, validity, ruleset
selection, or scope verdicts (ADR-009 §1).

**Empirical-provenance caveat.** Some Yandex cells are informed by the Yandex
sitemap file-analysis tool (`https://webmaster.yandex.com/tools/sitemap/`). It is
an authoritative Yandex surface but **not** guaranteed identical to the production
crawler, and — per the tester-provenance rule above — it does **not** make a cell
`documented`. Tool evidence enters the tables only as an `application_choice`
(executable) or `advisory` (diagnostic), never as a verdict quoted from docs; such
cells are marked *(tester-grounded)*, and a production-verification backlog exists
(`SITE-jufaqaql`). Fetch/crawl-time behavior (§12.4, crawl-order effects in §12.7)
is production-only and is never asserted from the tester. The tool UI needs a login
and preserves no stable, quotable transcript, so the durable citation is the
reproducible probe corpus + observations to be recorded in the follow-up references
slice, not the tool URL alone.

### 12.1 Per-source context and authority

ADR-009 §1 owns these four **per-source** axes; `sitemapr` owns their (extensible)
value sets:

- **`submission_channel`** — how the artifact was submitted:
  `search_console_api` | `webmaster_tools` | `user` | `import` | `absent` (also a
  child that inherits no submission facts — see the per-source invariant below).
  **`discovered` is not a submission value.**
- **`discovery_provenance`** — how it was found: `organic` |
  `robots_txt_reference` | `supplied` | `guessed_path` | `index_child` |
  `archive_derived`. A robots.txt reference *used as cross-site trust* is distinct
  from robots.txt *discovery*. This set reconciles with the existing source
  vocabularies in `architecture.md` — the provenance of a source record
  (`submitted-directly`, `submitted-list`) and the
  `discover_sitemaps()` `provenance` column (`guessed-path`, `robots`, `seed`,
  `child-of-index`): `supplied`≈`seed`/`submitted-*`, `robots_txt_reference`≈`robots`,
  `guessed_path`≈`guessed-path`, `index_child`≈`child-of-index`. A sitemap in an
  archive (`archive_derived`) has neither.
- **`property_scope`** — the verified Search Console properties a submission is
  bound to, one or several; it does not by itself grant authority beyond them.
  Each is written as Search Console names it, and any other text is refused
  (#132, quotes in §12.9):
  - `sc-domain:example.com`, a domain property, covers the domain and its
    subdomains on every protocol, port and path. No `www.`, no public suffix,
    no `*`, and no name without a dot.
  - `https://example.com/shop/`, a URL-prefix property, covers the URLs that
    start with it, compared as normalized URLs. Another scheme, subdomain or
    port is not covered, and the prefix ends with `/`, which may be left out
    after a host alone.
  - Google's page says nothing about ports. A URL with another port does not
    start with the prefix. A domain property names no port, so it has them all.
- **`authority_evidence`** — **structured, never boolean**:
  `verified_property_set` | `target_host_robots_reference` | `same_location_default`
  | `absent` | `conflicting`.

**Per-source invariant (ADR-009 §1): a sitemap-index child inherits nothing
implicitly.** Explicit rules:

- *Scope* — a child's own `<loc>` establishes its scope, by scheme, host, port
  and path (§12.2); it is
  not inherited from the parent index.
- *Authority* — a child's authority is established **only by that child's own
  evidence**: its own verified property (`verified_property_set`), its own
  target-host robots.txt reference (`target_host_robots_reference`), or a
  same-location default (`same_location_default` — the child's own `<loc>`
  co-located with the robots.txt that references it). Google is the exception,
  below.
- *Conflict* — when a child's evidence is missing or disagrees with the parent's
  (e.g. different host, no own evidence), that child's `authority_evidence` is
  `absent` or `conflicting`; report per child via `subject_ref` (§8;
  `findings-contract.md`), never a single index-wide authority result. Google is
  the exception here too.
- *Google* — an index that was submitted submits the sitemaps it lists ("a way to
  submit many sitemaps at once", §12.9), and the one that a robots.txt names
  stands for them too ("You don't need to list each individual Sitemap listed in
  the index file", sitemaps.org). So under `google` the submission and authority
  facts given for an index hold for what it lists, and `property_scope` still
  bounds the authority. Bing and Yandex document no such rule, and none of their
  rules depends on these facts (ADR-009 §1, amended by #118).

Sources: Google "Submit your sitemap" / "How to cross-submit" / GSC report
(`https://developers.google.com/search/docs/crawling-indexing/sitemaps/build-sitemap`,
`https://support.google.com/webmasters/answer/7451001`); Bing sitemaps help;
Yandex "Download the Sitemap".

### 12.2 Three independent scope relations

Three **separate** evaluators and findings — never collapsed into one validity
result or one "downgrade":

**(a) sitemap → listed page** (`<loc>` scope; baseline
`PROTOCOL_URL_OUT_OF_SCOPE`, §4/§7):

| ruleset | rule | provenance |
|---|---|---|
| `sitemaps.org` | same scheme+host+port, same-or-lower directory (protocol scope; note `sitemapr`'s §4/§7 baseline *mechanics* currently enforce the host + directory dimensions) | `documented` |
| `google` | same rule, **but** the page-directory restriction is waived when `submission_channel = search_console_api`, **and** the same-host restriction is likewise relaxed for a cross-site page whose host is covered by verified cross-submission (established by (c)) — context-dependent validity rules, not severity downgrades | `documented` |
| `bing` | inherits the baseline same-host + same-or-lower-directory scope; no modern Bing directory exception is documented (the absence is itself a `documentation_gap`, noted after the table — the *enforced* rule is the inherited one) | `inherited_protocol` |
| `yandex` | same domain, same-or-lower directory; for details its error dictionary links to the protocol page, which requires the same scheme and host; **no ownership exception** | `documented` |

**(b) sitemap index → child sitemap** (index-child scope; index nesting
forbidden by sitemaps.org, §8):

| ruleset | rule | provenance |
|---|---|---|
| `sitemaps.org` | children must be on the **same site** as the index ("can only specify Sitemaps that are found on the same site"). The protocol states **no** directory restriction on the child *files* — the same-or-lower-directory rule applies to URLs *within* a sitemap, not to index children | `documented` |
| `google` | same-site retained **and** children must be in the **same-or-lower directory** as the index (Google-specific, from large-sitemaps — not baseline); a cross-site child is allowed only when configured cross-submission establishes it (by (c)), and must then still be in that directory, for which Google states no waiver | `documented` |
| `bing` | inherits the baseline same-site rule; modern cross-site child behavior is not documented (a `documentation_gap`, noted after the table — the *enforced* rule is the inherited same-site one) | `inherited_protocol` |
| `yandex` | same-site children (its error dictionary lists a mismatch as a warning); no ownership exception documented | `documented` |

**Validation coverage.** The protocol requires same-site children. For
compatibility, `sitemapr` skips this check both by default and when you
explicitly select `sitemaps.org`. A baseline result therefore leaves
index-child scope unevaluated. Only the Google, Bing and Yandex overlays
can emit the [`INDEX_CHILD_OUT_OF_SCOPE` warning](findings-contract.md#registry-ruleset-column).

**(c) authority evidence → represented site** (cross-site authority; structured
`authority_evidence` from §12.1):

| ruleset | rule | provenance |
|---|---|---|
| `sitemaps.org` | cross-submit trust: a sitemap may be hosted on a different host when the **target host's robots.txt** references it (`target_host_robots_reference`) — the protocol's "prove you own the host by pointing `robots.txt` at the Sitemap" mechanism; otherwise a same-location default (`same_location_default`) | `documented` |
| `google` | verified property (`search_console_api`) **or** an exact target-host robots.txt reference | `documented` |
| `bing` | submission is for a verified site; the 2008 robots.txt cross-domain trust workflow is **not restated** in current docs — do **not** invent a current exception | `documentation_gap` |
| `yandex` | submission is bound to the selected verified site; no cross-site ownership exception documented | `documented` |

Page scope (a) and index-child scope (b) can yield **different** verdicts for the
same file; they stay independent.

**Combining (a) and (c).** The evaluators stay independent in *what they report*,
but a hard page-scope failure from (a) (`PROTOCOL_URL_OUT_OF_SCOPE`) MUST be
suppressed to an engine-accepted result when (c) establishes authority for that
page's host (Google verified cross-submission; an exact target-host robots.txt
reference; the baseline cross-submit mechanism). A robots.txt reference does so
only for a page on another site than the sitemap: both Google and sitemaps.org
describe it as the way to host a sitemap elsewhere, and neither says that it
lifts the directory rule on the sitemap's own site (#121). Absent authority
evidence, (a)'s out-of-scope finding stands. This keeps the relations independent while preventing
a legitimate cross-site GSC (or robots.txt-cross-submitted) sitemap from emitting a
false hard failure — the authority result governs, it does not merely downgrade
severity. Sources: sitemaps.org "Sitemap file location";
Google build-sitemap + large-sitemaps
(`.../sitemaps/large-sitemaps`); Yandex error-dictionary "Incorrect URL
(doesn't match the Sitemap file location)".

### 12.3 Supported formats by ruleset

Parse capability is **orthogonal** to engine acceptance (§1): `sitemapr` may
parse a format an engine does not accept and emit a ruleset finding. States:
`supported` / `unsupported` / `not_documented`.

| format | `sitemaps.org` | `google` | `bing` | `yandex` |
|---|---|---|---|---|
| XML `urlset` / index | supported | supported | supported | supported |
| Text | supported | supported | supported | **supported** *(tester: clean)* |
| RSS 2.0 | supported | supported | supported | **unsupported** *(tester: recognized as "Sitemap RSS-file", item links extracted, but standard channel children error — parse-then-reject)* |
| Atom 1.0 | supported | supported | supported | **unsupported** *(tester: root `<feed>` rejected, 0 links)* |
| Atom 0.3 | supported | `not_documented` | supported | unsupported |
| mRSS | — | supported (video) | — | unsupported |

`—` is **not** one of the three states: it means *not applicable* (the format is
not part of that engine's format list and has no baseline row — e.g. mRSS predates
neither the sitemaps.org nor the Bing list). **Per-cell provenance:** every
`supported`/`unsupported` cell is `documented` from the engine's current format
list, except that the sitemaps.org column and every overlay cell that merely
repeats it are `inherited_protocol`, and Google **Atom
0.3 = `not_documented`** (absent from Google's current format list — recorded as
absent, not asserted unsupported; a one-shot live-submit check is deferred to
`SITE-jufaqaql`). The Yandex cells are `documented` from its "Formats supported"
page (XML + TXT supported; RSS/Atom not); the tester only **corroborates** them and
adds the RSS *parse-then-reject* mechanism detail (`advisory`, tool-observed). Sources: sitemaps.org "Other Sitemap formats"; Google
build-sitemap; Bing Webmaster sitemaps help; Yandex "Formats supported by
Yandex" + tester (§12.0 caveat). Bing's 2009 XML-only statement is historical
(§12.6), not normative.

### 12.4 Sitemap-fetch handling

Sitemap-fetch status is its **own** sparse table — kept separate from the
robots.txt status policy (robotstxtr / ADR-009) and from ordinary-page status.
Never reuse either matrix here.

| ruleset | rule | provenance |
|---|---|---|
| `yandex` | the sitemap request must return **exactly `200 OK`**; a non-200 is not processed; a redirect is surfaced as a condition to remove (fetch enforcement is production — see `SITE-jufaqaql`) | `documented` |
| `google` | the sitemap must be fetchable by Googlebot, with documented 4xx / HTTP fetch-error categories | `documented` |
| `bing` | no published sitemap-specific HTTP-status map | `documentation_gap` |
| `sitemaps.org` | the protocol page's "HTTP 200" refers to the legacy **ping** acknowledgment, **not** sitemap-file retrieval | `documented` |

Separate atomic facts (not competing tags in the cells above): Google publishes
**no** exhaustive per-status acceptance table (`documentation_gap` — so do **not**
synthesize per-code verdicts); and the sitemaps.org anonymous ping is **deprecated**
(`advisory` — Google 2023, Bing 2022). Do **not** synthesize a per-status
acceptance table for Google/Bing, and do not
promote general HTTP/page-indexing status rules into sitemap-fetch behavior.
Sources: Yandex "File requirements" / "Sitemap isn't processed"; Google GSC
sitemap fetch errors (`.../answer/7451001`); sitemaps.org "Submitting your
Sitemap via an HTTP request".

### 12.5 Encoding and URL requirements

Baseline (`inherited_protocol`, §2/§4/§7): UTF-8 file; entity-escape
`& ' " < >`; URLs URL-escaped, RFC-3986 (URI) / RFC-3987 (IRI); `<loc>` < 2,048
chars. `google`: UTF-8 + fully-qualified absolute URLs, crawled as listed
(`documented`). `bing`: full protocol support, no documented encoding/URL
deviation (`inherited_protocol`; Bing 2025 post).

**Yandex** *(tester-grounded; §12.0 caveat)*:

| aspect | behavior | provenance |
|---|---|---|
| URL length (hard) | the error-dictionary documents a hard limit ("URL length exceeds the limit (1024 characters)"); `sitemapr` enforces it as: a `<loc>` whose **percent-decoded** length exceeds ~1,024 chars is rejected. Length is measured on the **decoded whole URL** (a `%`-encoded value that decodes short is accepted; the query string counts; **not** per path-segment) — this decoded/whole-URL reading, and treating 1,024 as operative over the requirements-page 2,048, is the executable interpretation | `application_choice` (resolves the doc conflict; error-dict 1,024 is the `documented` basis) |
| URL length (soft) | a separate per-tag byte guard, "Data limit exceeded in tag `<loc>`", fires for long **raw** `<loc>` content — the observed WARNING boundary is **~1,200–1,500 raw bytes** (probe: raw 1,500 already warns), i.e. *below* the requirements page's 2,048; surfaced as a warning | `advisory` (tool-observed) |
| BOM | **optional**: a missing BOM is clean, a UTF-8 BOM is tolerated, and only a **non-UTF-8** leading BOM errors ("Invalid byte sequence in BOM") — agrees with the baseline (§3), no per-engine override | `inherited_protocol` |
| raw Cyrillic URL | accepted, raw or percent-encoded ("recognizes the Cyrillic URLs both in original and encoded format") | `documented` |
| other raw non-ASCII / raw IDN host | accepted — the baseline RFC-3987 (IRI) allowance, tester-confirmed. The finding `PROTOCOL_URL_NOT_ESCAPED` keeps this tag, because the rule it reports comes from the protocol | `inherited_protocol` |

Notes: the requirements-page "2,048 total = 1,024 domain + 1,024 path" framing is
**superseded for the hard cap** — the operative hard limit is ~1,024 on the
**decoded** URL (the error-dictionary figure). The requirements-page 2,048 is *not*
a clean observed boundary: the soft raw-byte data-guard already warns at
~1,200–1,500 bytes, so nothing is accepted cleanly up to 2,048. The
`documentation_conflict` is thereby **resolved empirically**. With a short host the
whole-URL-vs-path-component distinction is **not separable** in the probe (the two
predictions coincide), so modeling the hard cap as ~1,024 on the **decoded whole
URL** is an `application_choice` (the error-dictionary "1,024" is the `documented`
basis it rests on); it is **not** itself a documented Yandex statement. The **BOM** result **agrees with
the baseline** and requires **no change to §3**; robots.txt byte behavior is
**not** imported (ADR-009 non-goal). The **raw-IRI** result is compatible with the
baseline RFC-3987 allowance and with `sitemapr`'s existing `info`
`PROTOCOL_URL_NOT_ESCAPED` (§7 item 5, ADR-005) — under the `yandex` ruleset that
`info` may be relabeled *engine-accepted* rather than flagged. Not constructable
(note only): a host > 1,024 chars is impossible (DNS caps a hostname at 253), so
the "1024 domain" bucket cannot be exercised. Sources: Yandex "File
requirements" + error-dictionary + tester; sitemaps.org "Entity escaping" / "XML
tag definitions"; Google build-sitemap.

### 12.6 Limits: document-format vs submission/property

**Document-format limits** (file conformance; §2 already carries these):

| bound | value | rulesets | provenance |
|---|---|---|---|
| URLs per sitemap | 50,000 | baseline / google / bing / yandex | `documented` / `inherited_protocol` |
| child sitemaps per index | 50,000 | baseline / google / bing / yandex | `documented` / `inherited_protocol` |
| uncompressed size | **50 MB** — the baseline states **52,428,800 bytes** (50 MiB); Google, Bing and Yandex say "50 MB" without a byte figure | baseline / google / bing / yandex | `documented` |
| `<loc>` length | baseline < 2,048; **yandex ~1,024 decoded** (§12.5) | — | see §12.5 |

**Submission / property limits** (operational, not file conformance):

| bound | value | ruleset | provenance |
|---|---|---|---|
| sitemap-index files per Search Console site | 500 | `google` | `documented` (a **submission** cap, not a file rule) |

**Historical / obsolete** (labeled, non-normative): Bing **2008 10 MB** and
**2009 XML-only** are superseded by Bing's Sep-2023 post (50 MB) and current help (formats);
they must **not** enter the `bing` ruleset. Parity: 50 MB is **52,428,800 bytes**
(binary MiB), *not* the round 50,000,000 — `sitemapr` is correct
(`R/protocol-validate.R:250`); the sitemap-validator fix is tracked under
`SMV-idhjmljf`. Sources: sitemaps.org (verbatim "50MB (52,428,800 bytes)");
Google build-sitemap + large-sitemaps; Bing Sep-2023 post (size) + Jul-2025 post
(counts); Yandex "File requirements". The text of Bing's Nov-2016 size
announcement is no longer on its page (§12.9).

### 12.7 Metadata semantics by ruleset

Syntax validation stays **separate** from engine use (§4); advisory metadata is
**never** turned into a validity failure: no bad value here is an `error`. A bad
`lastmod` is a `warning`, a bad `changefreq` is `info`, and a bad `priority` is
`info`, or a `warning` under `yandex`, the one engine that uses it. Per-field states:
`validated_and_used` | `accepted_advisory` | `accepted_but_ignored` |
`behavior_undocumented`.

| field | `sitemaps.org` | `google` | `bing` | `yandex` |
|---|---|---|---|---|
| `lastmod` | optional | used **only if** consistently accurate | key recrawl signal | accepted; date & datetime, **date-only included** |
| `changefreq` | hint | ignored | ignored | accepted; effect `behavior_undocumented` |
| `priority` | intra-site hint | ignored | ignored | accepted; **documented to affect crawl load order** (effect production-only) |

Provenance (each cell maps to one of the four states):
`sitemaps.org` `lastmod`/`changefreq`/`priority` = `accepted_advisory`
(`inherited_protocol`); Google `changefreq`/`priority` = `accepted_but_ignored`
(`documented`), `lastmod` conditional-use ≈ `validated_and_used` when accurate
(`documented`); Bing `changefreq`/`priority` = `accepted_but_ignored`
(`documented`, 2025 supersedes 2023 "largely disregards"), `lastmod` =
`validated_and_used` (`documented`); Yandex `lastmod` = `accepted_advisory`
(accepted date & datetime, `documented`; Yandex's own example is date-only), `priority` crawl-order = `documented` (docs) but
**production-unverified** (`SITE-jufaqaql`), `changefreq` = `behavior_undocumented`.

**Google** lists an invalid `lastmod` as the error "Invalid date"
(`PROTOCOL_LASTMOD_INVALID`, `documented`) and says that `lastmod` is useful only
"in a supported date format". For `changefreq` and `priority` it has only the
general error "Invalid tag value", which names neither tag, so those two codes
stay `inherited_protocol`. An RSS `<pubDate>` is checked as an RFC 822 date, the
format RSS 2.0 asks for, and an invalid one gets the same code.

**Yandex** lists an invalid `lastmod` and an invalid `priority` as warnings in its
error dictionary (`documented`). It has no entry for `changefreq`: we saw that
warning only in its sitemap checker (2026-07-16), so
`PROTOCOL_CHANGEFREQ_INVALID` is `advisory`. In all three cases the checker kept
the URL as a valid link; the dictionary does not say so (`advisory`). Unknown
tags are ignored ("The robot ignores unsupported elements", `documented`).
A per-tag byte guard also fires on over-long tags ("Data limit exceeded" or "Too much data in tag"). The
limit of **100 bytes** for `lastmod`/`changefreq`/`priority` is `documented` as
the largest allowed size, so it fires above 100; the
**~1,200–1,500 raw bytes** for `<loc>` (§12.5) are tool-observed, and it fires
from 1,500. One code,
`PROTOCOL_TAG_DATA_LIMIT_EXCEEDED`, reports both, so it keeps the weaker tag,
`advisory`. Index `lastmod` refers to the child sitemap
**file**, not its pages (baseline; §4/§8; `inherited_protocol`). Sources: sitemaps.org
"XML tag definitions"; Google "Additional notes about XML sitemaps"; Bing 2025
post; Yandex "Formats supported" + "Warnings" + tester.

### 12.8 Findings encoding (model) and non-goals

Per ADR-009 §6, per-engine findings **extend** the shared contract, they do not
fork it: shared codes for shared semantics, plus **additive** versioned
`ruleset` / revision / context / provenance fields; new engine-specific codes
only where a rule is genuinely engine-specific. The existing ten-column result
(§10; `findings-contract.md`) stays a stable, legacy-compatible contract; the
per-engine context is additive, never a silent widening of the pinned table.

This section **does not mint new code strings.** Where a per-engine rule implies
a new code (e.g. a Yandex decoded-length rule distinct from
`PROTOCOL_URL_TOO_LONG`, or the Yandex per-tag data-guard distinct from
`PROTOCOL_SIZE_EXCEEDED`), it is described here and the literal code is
**registered in the findings-registry slice**, not invented in the spec.
Existing codes (`PROTOCOL_URL_OUT_OF_SCOPE`, `PROTOCOL_URL_TOO_LONG`,
`PROTOCOL_URL_NOT_ESCAPED`, `PROTOCOL_SIZE_EXCEEDED`, the `PROTOCOL_LASTMOD_*`
set, `INDEX_CHILD_COUNT_EXCEEDED`, …) are reused where semantics match.

**Non-goals** (ADR-009 §8, restated for the sitemap side): no content/grammar
validation of robots.txt; no crawler-lifecycle emulation; **Bing** sitemap
status/cross-site behavior is **not invented** — undocumented Bing cells stay
`documentation_gap`; general HTTP / page-indexing guidance is **not** promoted
into sitemap-specific behavior; historical values are labeled, never normative.

### 12.9 Evidence for the documented rules, read 2026-12-24

Every quote below was read on 2026-12-24 on the engine's own page (those of
§12.1 on 2026-12-25). "What it does"
is behavior the page states. "What it calls it" is only the label the engine
gives the problem: Google labels come from G-report and Yandex labels from
Y-errors, whatever page the quote is from ("Redirect" is from Y-submit). "Not
stated" means that the quoted page names no effect.

- **G-build**: <https://developers.google.com/search/docs/crawling-indexing/sitemaps/build-sitemap>
- **G-large**: <https://developers.google.com/search/docs/crawling-indexing/sitemaps/large-sitemaps>
- **G-report**: <https://support.google.com/webmasters/answer/7451001>
- **G-property**: <https://support.google.com/webmasters/answer/34592>
- **G-sites**: <https://developers.google.com/webmaster-tools/v1/sites>
- **G-lastmod**: <https://developers.google.com/search/blog/2023/06/sitemaps-lastmod-ping>
- **B-help**: <https://www.bing.com/webmasters/help/Sitemaps-3b5cf6ed>
- **B-2025**: <https://blogs.bing.com/webmaster/July-2025/Keeping-Content-Discoverable-with-Sitemaps-in-AI-Powered-Search>
- **B-2023-09**: <https://blogs.bing.com/webmaster/2023/9/How-to-Use-the-new-Sitemap-Index-Coverage-to-Improve-Your-Site-s-Index-Coverage/>
- **B-2023-02**: <https://blogs.bing.com/webmaster/february-2023/The-Importance-of-Setting-the-lastmod-Tag-in-Your-Sitemap>
- **Y-file**: <https://yandex.com/support/webmaster/en/controlling-robot/sitemap>
- **Y-errors**: <https://yandex.com/support/webmaster/en/error-dictionary/sitemap>
- **Y-submit**: <https://yandex.com/support/webmaster/en/indexing-options/sitemap>
- **S-protocol**: <https://www.sitemaps.org/protocol.html>

B-help shows its text only in a browser that runs JavaScript, so it was read
from a rendered copy.

| Rule | Page | Quote | What it does | What it calls it |
|---|---|---|---|---|
| **§12.1 the sitemaps of a submitted index** | | | | |
| sitemaps.org | S-protocol | "If you have a Sitemap index file, you can include the location of just that file. You don't need to list each individual Sitemap listed in the index file." | reads the listed sitemaps of an index that a robots.txt names | — |
| google | G-large | "Once you've split up your sitemap, you can use a sitemap index file as a way to submit many sitemaps at once." | submits the listed sitemaps with the index | — |
| google | G-build | "You can include the sitemaps in a sitemap index file if you prefer and work with that sitemap index from here on." | accepts sitemaps for several sites when the index that lists them is submitted through Search Console | — |
| google | G-property | "A Domain property aggregates data for all subdomains, protocols, and subpaths of the property." | includes them | — |
| google | G-property | "a child domain doesn't contain data about the parent domain" | leaves the parent domain out | — |
| google | G-property | "Don't include a www prefix." and "We don't support domain-property verification of public suffixes." | has no such domain property | — |
| google | G-property | "Any URLs that begin with this prefix are included in that property." | includes them | — |
| google | G-property | "Includes only URLs with the specified prefix, including the protocol (http/https)." | leaves out another protocol, and another subdomain ("www. does not match") | — |
| google | G-property | "Specify the full URL prefix for your property, including the final / mark." | not stated | — |
| google | G-sites | "`sc-domain:example.com` (for a Domain property)" | names a domain property so in its API | — |
| **§12.2a page scope** | | | | |
| sitemaps.org | S-protocol | "URLs that are not considered valid are dropped from further consideration." | drops the URL | — |
| google | G-build | "unless you submit your sitemap through Search Console, a sitemap affects only descendants of the parent directory" | applies the sitemap only to pages in or below its directory, unless it was submitted through Search Console | — |
| google | G-report | "Your sitemap includes some URLs that are at a higher level or different domain than the sitemap file." | not stated | error "URL not allowed", in a report that lists only submitted sitemaps |
| yandex | Y-errors | "A file located in a directory must contain a URL from the same directory or its subdirectories." | not stated | error "Incorrect URL (doesn't match the Sitemap file location)" |
| yandex | Y-file | "Specify only page links of the domain where the file will be located." | not stated | — |
| **§12.2b index-child scope** | | | | |
| sitemaps.org | S-protocol | "A Sitemap index file can only specify Sitemaps that are found on the same site as the Sitemap index file." | not stated | — |
| google | G-large | "The referenced sitemaps must be hosted on the same site as your sitemap index file. This requirement is waived if you set up cross-site submission." | not stated | — |
| google | G-large | "Sitemaps that are referenced in the sitemap index file must be in the same directory as the sitemap index file, or lower in the site hierarchy." | not stated | — |
| yandex | Y-errors | "The Sitemap index file can include the URLs of sitemap files located on the same site." | not stated | warning "Incorrect URL (doesn't correspond to Sitemap index file location)" |
| **§12.2c cross-site authority** | | | | |
| sitemaps.org | S-protocol | "By modifying the robots.txt file on www.host1.com and having it point to the Sitemap on www.sitemaphost.com, you have implicitly proven that you own www.host1.com." | accepts the cross-host sitemap | otherwise a "cross submission" error |
| google | G-build | "To submit cross-site sitemaps that are hosted in a single location, you can either use Search Console or robots.txt." | accepts either route | — |
| yandex | Y-file | "Place the file on the same domain as the site that it was created for." | not stated | — |
| yandex | Y-file | "Make sure that the site address matches, including the protocol (HTTP/HTTPS) and the www prefix (if it is included)." | may leave the file unprocessed; the line is in the list of reasons for that | — |
| **§12.3 formats** | | | | |
| google | G-build | "Google supports the sitemap formats defined by the sitemaps protocol." | accepts XML and text | — |
| google | G-build | "Google accepts RSS 2.0 and Atom 1.0 feeds." | accepts them; Atom 0.3 is not mentioned | — |
| google | G-build | "You can use an mRSS (media RSS) feed to provide Google details about video content on your site." | accepts it for video | — |
| bing | B-help | "Atom 0.3 and 1.0" | accepts them, with XML, RSS 2.0 and text in the same list | — |
| bing | B-2025 | "Up to 50,000 child sitemap files referenced within a single sitemap index file." | accepts index files | — |
| yandex | Y-file | "Yandex supports XML and TXT formats." | accepts them | — |
| yandex | Y-file | "Yandex search doesn't support sending RSS and Atom feeds with the Sitemap file." | does not use feeds (`ENGINE_UNSUPPORTED_SITEMAP_FORMAT`) | — |
| **§12.4 fetching the sitemap** | | | | |
| sitemaps.org | S-protocol | "The HTTP 200 response code only indicates that the search engine has received your Sitemap" | about the ping, not the file | — |
| google | G-report | "Google encountered a 400-level HTTP error when when attempting to download your sitemap." | retries "for a few days", then stops | "HTTP error" |
| yandex | Y-file | "an HTTP code other than 200 is returned when the robot tries accessing it, the file will not be processed by the robot" | does not process the file | "HTTP error" |
| yandex | Y-submit | "Remove the redirect and inform the robot about the update" | not stated | status "Redirect" |
| **§12.5 encoding and URLs** | | | | |
| google | G-build | "The sitemap file must be UTF-8 encoded." | not stated | — |
| google | G-build | "Use fully-qualified, absolute URLs in your sitemaps." | not stated | "URLs not followed", for relative URLs |
| google | G-build | "Google will attempt to crawl your URLs exactly as listed." | crawls the URL as written | — |
| yandex | Y-errors | "URL length exceeds the limit (1024 characters)." | not stated | error "URL too long" |
| yandex | Y-file | "The total character limit is 2048." | not stated; 1,024 for the domain and 1,024 for the path | — |
| yandex | Y-file | "The Yandex robot recognizes the Cyrillic URLs both in original and encoded format." | accepts raw Cyrillic URLs | — |
| **§12.6 limits** | | | | |
| sitemaps.org | S-protocol | "each Sitemap file that you provide must have no more than 50,000 URLs and must be no larger than 50MB (52,428,800 bytes)" | not stated | — |
| sitemaps.org | S-protocol | "Sitemap index files may not list more than 50,000 Sitemaps" | not stated | — |
| google | G-build | "All supported formats limit a single sitemap to 50MB (uncompressed) or 50,000 URLs." | not stated | errors "Too many URLs", "Sitemap file size error" |
| google | G-large | "A sitemap index file may have up to 50,000 loc tags." | not stated | error "Too many sitemaps" |
| google | G-large | "You can submit up to 500 sitemap index files for each site in your Search Console account." | not stated | — |
| bing | B-2025 | "Up to 50,000 URLs per individual sitemap file." | not stated | — |
| bing | B-2025 | "Up to 50,000 child sitemap files referenced within a single sitemap index file." | not stated | — |
| bing | B-2023-09 | "each sitemap file size is less than 50 MB to ensure maximum discovery" | not stated | — |
| yandex | Y-errors | "A Sitemap file can contain a maximum of 50,000 URLs." | not stated | error "URL limit exceeded" |
| yandex | Y-errors | "The Sitemap index file can contain a maximum of 50000 URLs of Sitemap files." | not stated | error "The number of Sitemap files exceeds the limit" |
| yandex | Y-file | "The maximum size of the uncompressed file is 50 MB." | not stated | error "Maximum file size exceeded" |
| **§12.7 metadata** | | | | |
| google `lastmod` | G-build | "Google uses the &lt;lastmod&gt; value if it's consistently and verifiably (for example by comparing to the last modification of the page) accurate." | uses it to schedule crawls (G-lastmod: "as a signal for scheduling crawls") | — |
| google `lastmod`, invalid | G-lastmod | "For the lastmod element to be useful, first it needs to be in a supported date format" | needs a supported format before the date is "useful"; says nothing about the URL | error "Invalid date" |
| google `lastmod`, time without a zone | G-build | "you must also specify a time zone offset (for example, 2026-02-21T18:00:15+00:00) or the date is treated as invalid" | treats the date as invalid; says nothing about the URL | error "Invalid date" |
| google `priority`, `changefreq` | G-build | "Google ignores &lt;priority&gt; and &lt;changefreq&gt; values." | ignores both | none by name; a general "Invalid tag value" |
| bing `lastmod` | B-2025 | "The lastmod field in your sitemap remains a key signal, helping Bing prioritize URLs for recrawling and reindexing" | uses it | — |
| bing `lastmod`, dishonest | B-2023-02 | "we will suspect the validity of those dates and may disregard them" | may ignore the dates | — |
| bing `priority`, `changefreq` | B-2025 | "Optional sitemap tags like changefreq and priority are ignored by Bing" | ignores both | — |
| yandex `lastmod`, invalid | Y-errors | "The Lastmod tag contains an invalid date. The date must be in the the W3C Datetime format." | not stated | warning "Invalid lastmod tag value" |
| yandex `priority` | Y-file | "The robot loads pages one by one, sorted by the presence and value of the coefficient from 0.0 to 1.0." | uses it for load order | — |
| yandex `priority`, invalid | Y-errors | "Priority must be a number from 0.0 to 1.0." | not stated | warning "Invalid URL priority format" |
| yandex `changefreq` | Y-file | "Frequency of page changes." | not stated | no entry for an invalid value |
| yandex, long optional tags | Y-file | "The maximum size is 100 bytes." | not stated; given for `lastmod`, `changefreq` and `priority`, not for `loc` | "Data limit exceeded" as an error and "Too much data in tag" as a warning |
| yandex, unknown tag | Y-file | "The robot ignores unsupported elements when processing Sitemap and takes into account the data from the supported elements." | ignores the tag only | "Unknown tag", listed both as an error and as a warning |

**Statements that cover several rules.** They describe what happens to a sitemap
with errors, whatever the error:

- G-report, status "Has errors": "Any URLs that could be parsed without errors
  from the sitemap will be queued for crawling." It does not say which errors
  keep a URL out.
- G-report: "Issues affecting individual URLs within a sitemap won't prevent
  Google from continuing to read the sitemap".
- Y-errors, "Too many errors (processing terminated)": "There are more than 100
  errors found in the Sitemap file. Further processing of the file was
  terminated."
- Y-errors, "Multiple incorrect URLs in file (processing terminated)": "Sitemap
  file begins with consecutive incorrect URLs."

**Not readable on 2026-12-24.** Bing's
[November 2016 post](https://blogs.bing.com/webmaster/November-2016/Increasing-the-size-limit-of-Sitemaps-file-to-addr)
on the 50 MB limit shows a title and no text, also when rendered. Its byte figure
has no readable Bing source.

**Sources that disagree.**

- Yandex gives two URL lengths, 1,024 and 2,048 characters (§12.5).
- Yandex lists a missing UTF-8 byte-order mark both as the error "Wrong encoding"
  and as the warning "Encoding not UTF-8". Its checker accepted files without one
  (2026-07-16).
- Yandex's sitemap page says the file can "send information about localized site
  pages". Its page on
  [localized pages](https://yandex.com/support/webmaster/en/yandex-indexing/locale-pages)
  says "Yandex no longer supports using the Sitemap file for language versions."
  §13.3 follows the second.

---

## 13. Per-engine page-directive interpretation (Layer E)

Governing design: `docs/design/layer-e-page-inspection.md` §0.3, §5.1, §5.3.
Where §12 covers rules about the **sitemap document**, this section covers the
interpretation of directives found on the **pages a sitemap advertises** — the
`<meta name=robots>` / `X-Robots-Tag` fold (E.3) and hreflang reconciliation
(E.4). The §12.0 vocabulary, provenance tags, atomicity rule, and source
precedence apply here unchanged.

**No new ADR-009 axis.** The crawler-token vocabulary is not reinvented:
`robotstxtr` engine-contract-v1 already owns it, and this section documents
sitemapr's interpretation *on top of* that vocabulary.

### 13.0 Naming bridge — sitemap ruleset ↔ robots policy ruleset

The two value sets are **different axes** and are related by a documented
**preset** (ADR-009 §1 independence). Since 2026-12-25 (#137) an engine's preset
is also the default of a call for that engine's rules. The `rfc9309` preset is
only for a caller who asks for it: the default under the baseline is in the
second table.

| `sitemap_ruleset` (§12, sitemapr-owned) | `robots_policy_ruleset` (`robotstxtr`) |
|---|---|
| `sitemaps.org` (baseline / "no engine") | `rfc9309`, not a default |
| `google` | `google` |
| `bing` | `assumed_rfc9309`, with the `bing` matcher |
| `yandex` | `yandex` |

**Bing's row is an assumption, on purpose** (SITE-ubnaeanf, 2026-10-01). Bing
publishes no robots.txt status policy, so robotstxtr's `bing` policy ruleset is a
`documentation_gap` for every fetched status, 200 included: a context on it
never decides anything. robotstxtr sanctions `assumed_rfc9309` as the explicit
application policy to pair with its Bing matcher, on the condition that it is
never presented as Bing's own policy. The `bing` preset therefore matches with
Bing's matcher and token (`Bingbot`) and treats the fetch under RFC 9309 rules,
and the context records `policy_ruleset = "assumed_rfc9309"`. Yandex is not
treated the same way because Yandex documents its own status policy, which
robotstxtr implements as `yandex`. Provenance: `application_choice`.

**The default crawler of a ruleset** (#137). Where the caller names no crawler,
`validate_sitemap_ruleset()` and `audit_sitemap()` check robots.txt under the
rules of an engine for that engine's own crawler:

| rules | crawler | status policy and matcher |
|---|---|---|
| `sitemaps.org` | `*` | `google`, `google` |
| `google` | `Googlebot` | `google`, `google` |
| `bing` | `Bingbot` | `assumed_rfc9309`, `bing` |
| `yandex` | `Yandex` | `yandex`, `yandex` |

- **Each of these crawlers reads only its own group**, and the group `*` where
  the file has none for it (RFC 9309 §2.2.1). For a crawler that the caller
  names, the matcher decides: Google's reads the group `Googlebot` for
  `Googlebot-Image` before `*`. The message of a finding names the group whose
  rule decided.
- **The caller's choice wins.** `robots_user_agent` or `robots_context` holds for
  every ruleset of the call, also as `"*"`. A `robots_user_agent` has Google's
  status policy and matcher.
- **sitemaps.org belongs to no crawler**, so its findings are about `*`, under the
  defaults of `robots_context()`, as in `validate_sitemap()`.
- One request per site serves every ruleset of the call.

Provenance: `application_choice`. It is what the reader of an engine's findings
expects, not a mapping that an engine documents.

**Explicit carrier.** The robots axes are carried by
`robots_context(product_token, policy_ruleset, matcher_backend)`, and the
questions stay apart: "which engine's sitemap rules am I validating under" and
"which crawler does robots.txt let in" can have different answers in one call.

**This is live public surface** (SITE-fsawklnl). `robots_context()` and the
preset constructor `robots_context_preset()` are exported, and
`validate_sitemap_robots()` is the entry point that accepts one — the
robots-aware sibling of `validate_sitemap()`, parallel to how
`validate_sitemap_ruleset()` accepts a `ruleset_context()`.

**Both axes fit in one call** (SITE-otfmeyqx). Independence means the axes are
chosen separately, not that they cannot be chosen together — and until that
slice the exported surface confused the two, because each axis lived on its own
entry point and a caller wanting both had to run the pipeline twice and join.
`validate_sitemap_ruleset(x, sitemap_ruleset, robots_context =)` selects both;
`validate_sitemap_robots()` remains the shorthand for the robots axis alone and
is exactly the baseline case of it. Which call to reach for:

| want | call |
|---|---|
| neither axis | `validate_sitemap()` (`robots_user_agent=` string shorthand) |
| sitemap ruleset, and robots.txt for its own crawler | `validate_sitemap_ruleset(x, ruleset, check_robots = TRUE)` |
| robots only | `validate_sitemap_robots(x, context)` |
| both | `validate_sitemap_ruleset(x, ruleset, robots_context = context)` |

A `bing` sitemap ruleset with a `yandex`
robots context is a legal pair and each side is honored on its own terms: the
default above holds only where the caller names no crawler. Each axis
governs its own columns — the additive ruleset columns appear only under an
engine overlay, `robots_context` only when a context is supplied — so a
baseline call carrying a robots context returns exactly what
`validate_sitemap_robots()` returns.

The preset's values
are **expanded onto the returned context** rather than re-derived at use time,
so a caller reads back exactly which product token, policy ruleset and matcher
backend a preset selected; the result surfaces them again in a `robots_context`
list-column. `validate_sitemap(robots_user_agent =)` remains the string
shorthand and still widens onto the Google defaults.

The findings path is no longer Google-bounded. `ROBOTS_*` findings derive from
a row view sitemapr builds off the published `robotstxtr` v1 fields
(`robots_findings_view()`), not from the sibling's Google-only
`as_legacy_robots_decisions_v1()` shim, so every engine that evaluates also
produces findings. A test pins the two against each other under a Google
context, so E.5's byte-identical output (ADR-009 §5) cannot drift.

Two limits a caller should expect, both properties of the installed
`robotstxtr` rather than of this bridge:

- A backend whose published `matcher_availability` is `capability_unavailable`
  (RFC 9309 as of robotstxtr v0.3.0; Bing too under v0.2.0) decides nothing:
  every advertised URL surfaces as `ROBOTS_INDETERMINATE` rather than a guessed
  allow.
- A backend whose `token_policy` is `bounded_profiles` accepts only its own
  vendor profile tokens. robotstxtr v0.3.0 publishes the check as
  `robots_resolve_matcher_profile_v1()`, and `robots_context()` calls it, so a
  refused token is an error at construction (SITE-bthekpqx) rather than a run
  in which every URL is indeterminate. Yandex's bounded profile accepts
  `Yandex`, not `YandexBot`. `robots_context_preset()` carries an accepted
  token per engine, and a test also runs each preset end to end.

### 13.1 Crawler-token model — steal the vocabulary, do not invoke the matcher

Page-directive scoping reuses `robotstxtr`'s **product-token** vocabulary and
its published capability boundary, read from the **public** accessor
`robots_engine_contract_v1()$matcher_capability`
(`engine_backend_capability_v1()` is internal to `robotstxtr` and must not be
reached into):

| Backend | `token_policy` | Meaning for page-directive scoping |
|---|---|---|
| `google` | `arbitrary_valid` | any syntactically valid token may be named |
| `bing` | `bounded_profiles` | only the supported vendor profiles |
| `yandex` | `bounded_profiles` | only the supported vendor profiles |
| `rfc9309` | `rfc9309` | RFC 9309 token rules |

**Use vs. steal, by layer.** The robots matcher is *literally used* for the
**access** decision (E.5, E.1b, the §0.6 sitemap-blocked check). For page-directive
**interpretation** only the vocabulary is reused: matching a crawler name in
`<meta name="googlebot">` or a crawler-prefixed `X-Robots-Tag` is
**prefix/string matching on a token**, not robots.txt group selection, and the
matcher is never invoked for it.

**Why this boundary matters:** `robotstxtr` is a `Suggests`. Interpretation MUST
degrade gracefully when it is absent — only the access checks may gate on its
presence. Provenance: `application_choice`.

Carried over from `robotstxtr`'s own contract, the **anti-laundering rule**
applies here too: a decision computed under one engine's parsing reflects *that
engine's parsing*, never a prediction about the crawler a token happens to name.

### 13.2 The three-stage fold (E.3)

A naive "`noindex` in either channel wins" fold is **wrong** — it skips crawler
scoping and assumes a cross-engine conflict rule that does not hold. The model
is three stages:

1. **Extract** (Contract B): every directive fact, per channel
   (`<meta name=robots>` vs `X-Robots-Tag`), per crawler scope. Pure extraction,
   no interpretation.
2. **Crawler-applicability filter:** keep only directives applying to the target
   crawler for the chosen engine. Unscoped directives always apply; scoped
   directives apply only to their named crawler; general and engine-specific
   names combine. The target is the engine's web search. For Google that is
   `googlebot` ("for all text results"); `googlebot-news` is "for news results",
   and other names in the tag "are ignored" (robots meta tag page, read
   2026-12-26, #154). In an `X-Robots-Tag` a name holds for every rule after it,
   up to the next name (`application_choice`), and the rules of an unknown crawler
   count for no engine. `max-snippet`, `max-image-preview`, `max-video-preview`
   and `unavailable_after` have a colon and are no names.
3. **Engine fold:** resolve the surviving set to an effective directive.

| Engine | meta ≡ header | fold rule | channel-only notes | provenance |
|---|---|---|---|---|
| **Google** | yes | most-restrictive wins; the negative rules combine; `none` ⊇ `noindex` | non-HTML → header-only | `documented` (the general most-restrictive rule) |
| **Bing** | yes | most-restrictive wins, **explicitly cross-channel** — "if both forms present, the most restrictive applies" | not documented | `documented` |
| **Yandex** | yes | **allow-wins** — an explicit `index` / `all` overrides a `noindex` | `all` is meta-only | `documented` |

**Split cell (atomicity, §12.0).** For Google the *general* most-restrictive rule
is `documented`, but applying it **across channels** (meta vs header
specifically) has no worked example in Google's documentation. That atomic fact
is therefore separate and **`inferred`** — diagnostic only, and it may not drive
a hard verdict on its own.

**Note the divergence direction.** Google and Bing fold toward the *restrictive*
reading; **Yandex folds the opposite way** (an explicit allow overrides a
`noindex`). Engine divergence therefore only bites on an **explicit conflict**.
In the common case — `noindex` in exactly one channel with nothing opposing it —
all three engines agree; that agreement is `inferred` but safe.

**Must handle:** `none` (= `noindex,nofollow`), crawler-scoped meta names and
crawler-prefixed `X-Robots-Tag`, repeated or comma-separated headers and multiple
meta tags, and Yandex's channel-specific support.

**Out of scope for v0.2:** time-scoped directives (`unavailable_after`). The
check is therefore scoped to **effective `noindex`**, not full "indexability" —
canonical, HTTP status, and robots access also bear on whether a URL is really
indexable, and are reported by their own checks.

### 13.3 hreflang interpretation (E.4)

E.4 is a **reconciliation/consistency check, not a presence check**: the sitemap
and on-page methods are officially equivalent, so "missing on-page hreflang" is
not a defect when the sitemap carries it.

| Engine | sitemap-vs-page conflict verdict | provenance |
|---|---|---|
| **Google** | methods are equivalent; disagreement is a **consistency diagnostic** | equivalence `documented` |
| **Bing** | no equivalence, precedence, or reciprocity documented → diagnostic only | `documentation_gap` |
| **Yandex** | sitemap hreflang **discontinued**; validate on-page markup directly — the page is authoritative | `documented` |
| **sitemaps.org** | base spec defines no hreflang; `xhtml:link` is a Google extension | `documented` |

**Split cell (atomicity).** For Google the *equivalence of methods* is
`documented`; the **severity of a cross-method disagreement** is a separate
atomic fact with no primary source, so it is **`inferred`** — diagnostic only.
A sitemap-vs-page hreflang disagreement is never a hard failure.

**Do not conflate reciprocity with cross-method disagreement.** Google's
return-tag rule ("if two pages do not both point to each other, the tags are
ignored") is about **cross-page** pointing-back, not about a page disagreeing
with the sitemap. Cross-page reciprocity is **not safe under sampling**: a graph
built over a *sample* is incomplete by construction and would emit false
"no return tag" findings. It requires full corpus coverage, and the sampled
page-inspection path deliberately does not compute it.

### 13.4 Baseline behavior — `sitemaps.org` / "no engine"

Under the baseline ruleset there is **no engine fold to apply**. The page-layer
checks still run and still emit, as **generic consistency diagnostics** carrying
no per-engine interpretation:

- **E.2 canonical** — a mismatch is reported as a consistency diagnostic. Even
  under `google` this is deliberately softened: sitemap inclusion is an
  explicitly **weaker** canonicalization signal than a redirect or `rel=canonical`
  (`documented`), so a mismatch means "the page prefers a different canonical
  than the sitemap advertises", never "the sitemap is wrong".
- **E.3 noindex** — the channel codes (`PAGE_META_ROBOTS_NOINDEX`,
  `PAGE_XROBOTSTAG_NOINDEX`) report *what and where* the directive was seen.
  Without an engine overlay no fold verdict is computed, so the effective-
  indexability conclusion is omitted rather than guessed.
- **E.4 hreflang** — set disagreement is reported under the shared identity
  rules with no engine-specific severity.

Baseline emission is **suppression-free**: the checks are not silently disabled
without an engine, because the underlying facts are engine-neutral observations.
What an overlay adds is *interpretation*, not *detection*. Provenance:
`application_choice`.

### 13.5 Non-goals

This section does **not** mint new code strings; page-layer codes are registered
in the findings registry, not invented here. It does not promote general HTTP or
page-indexing guidance into sitemap-specific behavior, and it does not invent
undocumented engine behavior — undocumented Bing cells stay `documentation_gap`.

**Yandex `noindex` × robots.txt is deliberately absent.** The robots.txt-blocked
× `noindex` synthesis (design §5.4) is documented for Google and Bing only. The
equivalent Yandex case — URL-only indexing when robots.txt blocks the fetch —
is **not yet sourced from primary Yandex documentation** and is therefore not
encoded here in any form. It stays a `documentation_gap` until a primary quote
is obtained.

**Stamping requires the engine's own matcher.** The synthesis states an
*access* fact (robots.txt blocks the fetch) alongside an *interpretation* fact
(the page carries a `noindex`). The access half may only be attributed to an
engine whose **own** matcher produced it: both robots axes must name that
engine, and `robots_engine_contract_v1()` must report that matcher `available`
with its own `matcher_semantics`. This is §13.1's anti-laundering rule applied
to the synthesis. Under `robotstxtr` v0.2.0 the Bing matcher reported
`capability_unavailable`. Under v0.3.0 it is `available`, but robotstxtr's
`bing` policy ruleset is a `documentation_gap` for every fetched status, so a
fetched row under it never reaches a decision, and the `bing` preset's
`assumed_rfc9309` policy (§13.0) is not Bing's, so its axes do not both name
Bing. Either way, although the Bing *mechanic* is `documented`, no Bing
synthesis is emitted: a documented mechanic does not license borrowing another
engine's verdict. Provenance:
`application_choice`.

**The evaluated robots group is named in the message.** A decision for the `*`
group is not a claim about a crawler that may declare a group of its own, so
the synthesis reports which group was evaluated rather than implying the
engine's product token was matched. Provenance: `application_choice`.
