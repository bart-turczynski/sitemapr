# ADR-005: `<loc>` equivalence is a sitemapr lint; URL encoding conformance follows RFC-3986/3987

- Status: Accepted, amended 2026-12-16, 2026-12-22 and 2026-12-24 (see
  amendments below)
- Date: 2026-06-29
- Deciders: Bart Turczyński
- Related: `docs/architecture.md` (§5 URL-stack contract); `docs/sitemap-spec.md`
  (§7 Layer D URL rules); `docs/findings-contract.md` (Protocol codes); SITE-skdnucxy;
  SITE-nsixzwux (Layer D), SITE-fraetonj (D.1 `<loc>` URL rules + IRI identity)

---

## Context

Two early-design assumptions about `<loc>` validation turned out to rest on the
canonical (`rurl`-normalized) URL form, and a review against the authoritative
spec (<https://sitemaps.org/protocol.html>) showed they were stated more
strongly than the spec warrants:

1. **Duplicate detection.** D.1 emitted `PROTOCOL_DUPLICATE_LOC` whenever two
   entries shared the same **full RFC-3986 equivalence key** (`build_loc_key()`:
   IDNA host, `%41`≡`A` unreserved-octet decoding, dot-segment normalization,
   default-port collapse, host-case folding). The internal spec described this
   as "the sitemapr-owned normalized full-URL key."

2. **The canonical form was framed as a dedup/scoping key**, with a standing
   worry that normalizing URLs at all is "modifying when we should be
   validating."

What sitemaps.org actually says:

- On duplicates and URL comparison: **silent.** The spec never forbids the same
  URL appearing twice and never defines URL equivalence or normalization.
- On how URLs must be written: **mandated.** *"All URLs ... must be URL-escaped
  ..."* and *"Please check to make sure that your URLs follow the RFC-3986
  standard for URIs, the RFC-3987 standard for IRIs, and the XML standard."* The
  file *"must be UTF-8 encoded."*

So: declaring `/a/../b` ≡ `/b` or `%41` ≡ `A` a "duplicate" is a sitemapr
interpretation the spec does not require — but verifying a URL is properly
escaped per RFC-3986/3987 **is** a spec rule we were not yet surfacing.

### The reframe

The canonical form is not a modification we apologize for. **The delta between
the raw `<loc>` and its RFC-3986/3987-canonical form is itself the validation
signal.** We never replace the user's URL (the `read_sitemap()` tibble and every
finding's `subject_ref` carry the original bytes — ADR-004 posture preserved);
we compute what the URL canonically resolves to and report the *difference*.
Two distinct, spec-grounded findings fall out of that comparison, plus the
existing malformed-escape check.

---

## Decision

### 1. `<loc>` equivalence is a sitemapr lint, not a protocol rule

It stays (it is genuinely useful — duplicate/equivalent URLs waste crawl
budget), but it is documented as a **sitemapr-added lint** the spec does not
mandate, and it is communicated by *degree of confidence*, not as a flat
"duplicate":

| Case | Detection | Code | Severity | Message shape |
|---|---|---|---|---|
| Byte-identical `<loc>` repeats | raw-string equality | `PROTOCOL_DUPLICATE_LOC` | **warning** | "identical to entry N" |
| Canonical forms match, raw bytes differ | same URL key and password group | `PROTOCOL_URL_EQUIVALENT` | **warning** | "likely resolves to the same URL as entry N: `Y`" |

Both tiers are `warning`: a duplicate or likely-duplicate `<loc>` wastes crawl
budget either way, and downgrading the canonical-collision case to `info` would
bury the lede. The two codes stay distinct (different message and confidence —
byte-identical vs. "likely resolves to `Y`"), so the severity can be split later
without a code change if a quieter equivalence tier proves useful.

### 2. URL encoding conformance (RFC-3986/3987) becomes a first-class check

sitemaps.org requires URLs be URL-escaped and conform to RFC-3986 (URIs) **or**
RFC-3987 (IRIs). We surface the conformance gap via the same raw-vs-canonical
comparison:

| Case | Detection | Code | Severity |
|---|---|---|---|
| Malformed `%XX` (e.g. `%zz`) | raw bytes (`has_invalid_escape`) | `PROTOCOL_URL_INVALID_ESCAPE` (exists) | **error** |
| Raw Unicode / unescaped, but a **valid IRI** | `canonical(loc) != loc`, only IRI-legal chars | `PROTOCOL_URL_NOT_ESCAPED` (new) | **info** |
| Characters illegal even for an IRI (raw space, `<` `>` `{` `}` …) | `canonical(loc) != loc`, illegal char present | `PROTOCOL_URL_NOT_ESCAPED` (new) | **warning** |

Both URIs and IRIs are acceptable per the spec, so a raw-Unicode IRI is
**conformant** — the `info` advisory only tells the author which URI form
crawlers actually fetch (`Y`). Only characters illegal in *both* RFC-3986 and
RFC-3987 are a `warning`. XML entity-escaping of `& ' " < >` is a Layer C
(XSD/XML-parse) concern and is **not** duplicated here.

### 3. The fragment lint stays

`PROTOCOL_URL_FRAGMENT` (`info`) is kept: fragments are spec-legal but unusual
in a sitemap and ignored by crawlers, so flagging is helpful, not a defect.

### 4. `rurl` is gated behind a cheap non-ASCII/escape detector (performance)

`rurl::safe_parse_urls()` is ~70× slower than a raw `curl` parse (it `lapply`s
a per-URL R routine doing IDNA, PSL, and IRI→URI encoding). Running it over
every `<loc>` makes a max-size (50 000-URL) sitemap take ~90 s — the source of
the Layer D test stall.

`rurl` is invoked **only** for a URL whose canonical form can differ from its
raw bytes — i.e. the URL contains any byte ≥ 0x80 (Unicode → IRI/IDNA), or a
`%` (possible escape-normalization), or an ASCII character RFC-3986 would
percent-encode (space, `<`, `>`, …). Detection is a vectorized regex over the
raw strings (microseconds). Every other URL is already canonical ASCII; its key
is built with a cheap `curl`-level parse and no `rurl`.

**Safety invariant — the fast path is only taken where `rurl` is provably a
no-op**, so its output is byte-identical to "`rurl` on everything." Mixing fast
and `rurl` URLs within one document therefore cannot change any equivalence or
scope result: a Unicode host `café.com` (→ `rurl` → `xn--caf-dma.com`) and an
already-punycode `xn--caf-dma.com` (→ fast path, unchanged) still collapse to
one key. No `xn--` special-casing is needed for correctness; decoding `xn--`
back to Unicode is an optional message nicety only.

Scope checking (`PROTOCOL_URL_OUT_OF_SCOPE`) keeps using the canonical host and
only runs for URL-sourced sitemaps (those with an origin); it is out of scope
for this ADR.

---

## Consequences

### Positive
- Findings match the authority: the count/size/length/escaping rules are spec
  mandates; equivalence is labeled a sitemapr lint, not dressed as a protocol
  violation.
- The encoding-conformance gap sitemaps.org actually mandates is now surfaced.
- "Validate, don't modify" is satisfied explicitly: the raw bytes are reported;
  the canonical form is only ever a comparison key and a `resolves-to` hint.
- Both equivalence tiers surface at `warning` so a likely-duplicate is not
  buried; the distinct codes leave room to split severity later if needed.
- The 50 000-URL Layer D stall is removed for the common (ASCII) case without an
  approximate fast path — `rurl` runs only where it can change the answer.

### Negative / accepted trade-offs
- The non-ASCII/escape detector is deliberately conservative: URLs containing a
  `%` or a sub-delim are routed to `rurl` even when they would survive
  unchanged. Pure perf concession, zero correctness risk.
- `PROTOCOL_URL_EQUIVALENT` and `PROTOCOL_URL_NOT_ESCAPED` are new codes; the
  findings-contract code list and the registered-severity tables grow.
- The D.1 feature scenario asserting the canonical key's percent-encoded URI
  form, and the wording of the duplicate scenarios, are reframed to the
  warning-vs-info split (the scenarios that asserted the old flat behavior are
  updated, not deleted).

## Revisit conditions
- A future need to treat punycode/IRI hosts as *distinct* (rather than
  equivalent) for scope or dedup would reopen decision 4's no-op invariant.
- If `rurl` gains a vectorized (non-`lapply`) parse, the detector becomes a pure
  optimization that could be dropped without behavior change.

---

## Amendment (2026-12-16, SITE-gpmuzzwp)

This amendment records changes that have already merged (SITE-vrqvqxph,
SITE-ufnqdmck). It decides nothing new: no finding code, severity or registry
entry changes. Above, the Context calls the canonical form "RFC-3986/3987" and
the "full RFC-3986 equivalence key"; for `<loc>` **identity** (the key behind
`PROTOCOL_URL_EQUIVALENT`, scoping and the fetch URL) this section replaces that
wording. URL encoding **conformance** (§2) still follows RFC 3986/3987, and §4's
no-op invariant stands.

The key is not whatever the installed `rurl` defaults to. sitemapr pins the
parse and fixes up the query and user name where `rurl` releases differ.
The rules below cover the scheme, user name, host, port, path and query.
Tests emulate CRAN `rurl` 3.1.0's query and user name case handling and
also run against the installed `rurl`. The next amendment covers passwords.
Each rule names the code that guarantees it and the `tests/testthat/` test
that pins it.

1. **Identity follows the WHATWG URL standard.** `rurl_parse()` (`R/url.R`)
   calls `rurl::safe_parse_urls()` with `url_standard = "whatwg"`. An encoded
   slash is not a separator and an empty segment is kept, so `/a%2Fb` and
   `/a//b` are each a different key from `/a/b`; a WHATWG IPv4 shorthand such as
   `127.1` is read as `127.0.0.1`. Pinned by test-url.R "URL keys follow the
   WHATWG standard whatever rurl's default is" and "keys keep the RFC 3986
   equivalences and the WHATWG distinctions"; test-url.R
   "PROTOCOL_URL_EQUIVALENT fires for equivalent percent variants" checks that
   `/a%2Fb` and `/a/b` raise no `PROTOCOL_URL_EQUIVALENT`.
2. **Dot segments are resolved the WHATWG way.** `rurl_parse()` passes
   `path_normalization = "dot_segments"`, and WHATWG also resolves an encoded
   dot segment, so `/%2e%2e/x` keys as `/x`. Pinned by test-url.R "URL keys
   follow the WHATWG standard whatever rurl's default is" and "parse_url_adapter
   resolves dot-segments in the path".
3. **RFC 3986 §6.2.2.1-2 triplet normalization applies on top.** WHATWG keeps
   percent-triplets as written, so `url_normalize_triplets()` (`R/url.R`)
   normalizes them after the parse. In the path it decodes unreserved octets
   (ALPHA, DIGIT, `-`, `.`, `_`, `~`) and upper-cases the hex of the rest:
   `/%41` ≡ `/A`, `/%7Eu` ≡ `/~u`, `/a%2fb` ≡ `/a%2Fb`. In the query
   (`decode = FALSE`) it only upper-cases the hex of valid triplets:
   `?q=%c3%bc` ≡ `?q=%C3%BC`, while `?q=%7E` and `?q=~` stay distinct. Pinned by
   test-url.R "keys keep the RFC 3986 equivalences and the WHATWG distinctions"
   and "PROTOCOL_URL_EQUIVALENT fires for equivalent percent variants".

   A triplet immediately after a stray `%` or a `%` and one hex digit stays
   encoded, with its hex digits upper-cased. This keeps decoding from
   creating a new escape. `/%%32%30` keys as `/%%320`, distinct from `/%20`,
   and `/%4%31` stays `/%4%31` on repeated passes. Pinned by test-url.R
   "a stray percent cannot form a new triplet in a URL key" and test-input.R
   "a stray percent keeps sitemap fetch targets distinct".
4. **A scheme's default port is NA.** `url_drop_default_port()` (`R/url.R`)
   reports `:80` for http, `:443` for https and `:21` for ftp as NA on the
   `rurl` path (`rurl_parse()`) and the fast path (`url_fast_rows()`) alike, so
   it is not part of the key; a non-default port (`:8443`, or `:443` on http)
   is kept. Pinned by test-url.R
   "a default port is NA on the fast path and the rurl path alike",
   "build_loc_key collapses the scheme's default port to identity" and "a
   mismatched default port (http:443) is not collapsed".
5. **A malformed escape in the path or query keeps its case as written**
   (WHATWG). In the query, `url_query_keep_malformed()` (`R/url.R`, called
   from `rurl_parse()`) takes the case of the bytes after a malformed `%` from
   the input, undoing `rurl` 3.1.0's upper-casing; WHATWG's tab and newline
   stripping applies first. In a redirect target, `fetch_redirect_target()`
   (`R/fetch.R`) applies the same rule through
   `url_serialized_keep_malformed()` (`R/url.R`). In the path, `rurl` itself
   leaves a malformed escape as written (seen under CRAN 3.1.0 and the
   installed `rurl`, so `/a%zz` and `/a%ZZ` key apart), and rule 3 leaves the
   malformed escape alone. So `?q=%zz` and
   `?q=%ZZ` are different keys and never `PROTOCOL_URL_EQUIVALENT`. Either one
   still raises `PROTOCOL_URL_INVALID_ESCAPE` (§2, unchanged:
   `has_invalid_escape()` in `R/protocol-url-facts.R` reads the raw bytes).
   Pinned by test-url.R "a malformed query escape keys the same under any
   rurl", "a malformed query escape keys as written under installed rurl", "a
   resolved URL keeps the malformed escapes of its source" and
   "PROTOCOL_URL_EQUIVALENT ignores a malformed escape's case"; and by
   test-fetch.R "a fetch keeps a malformed query escape as written". For the
   finding, test-protocol-loc.R "invalid percent-escaping produces
   PROTOCOL_URL_INVALID_ESCAPE" pins the path only (`/a%ZZb`, `/a%2`); that
   `?q=%zz` and `?q=%ZZ` each raise it is `has_invalid_escape()` behavior seen
   by probe under both `rurl`s, not pinned by a test.
6. **User name escapes follow the query rules.** `build_loc_key()` calls
   `url_user_key()` (`R/url.R`) to restore malformed escapes from the
   original user name and upper-case valid triplets without decoding them.
   Thus `us%zz@` and `us%ZZ@` stay distinct, while `us%7e@` and `us%7E@`
   share a key distinct from `us~@`. The last `@` in the authority ends
   userinfo and the first literal `:` in userinfo ends the user name.
   Pinned by test-url-userinfo.R in both keys and `validate_sitemap()`
   findings (SITE-turazwyj).

Rules 1 and 2, and rule 5's path clause, come from `rurl`'s parser under the
pinned options. Rules 3, 4 and 6 and rule 5's query and redirect-target clauses
are sitemapr's own code, so they do not move when `rurl` does.

**Compatibility.** `DESCRIPTION` allows `rurl (>= 3.0.1)`, but these rules were verified only
under CRAN `rurl` 3.1.0 and the installed development `rurl`; `rurl` 3.0.1 is
not verified. Its WHATWG host parse differs: since 3.1.0 a host whose UTS-46
mapping yields a forbidden code point, such as a fullwidth `#` or `%` (U+FF03,
U+FF05), fails the parse (RURL-crsrkcoh), so rule 1 can give a different key
under 3.0.1.

## Amendment (2026-12-22)

The XML equivalence lint needs a finer comparison than the shared URL
string. WHATWG serialization includes a nonempty password, even with an empty
user name. Omitting it from comparison made distinct entries appear equivalent.
Adding it to `build_loc_key()` would copy it into messages and fetch targets.

For `urlset` and `sitemapindex`, the comparison key in decision 1 is the pair
of the shared URL string and a private password group. `url_password_group()`
in `R/url.R` groups parsed passwords within one validation batch. Absent and
empty passwords share a group. Literal case matters. As for user names, valid
escapes compare without regard to hex case, with no decoding, and malformed
escapes keep their original case. `loc_first_equivalent()` in `R/protocol-loc.R`
finds the first matching entry within the group. Byte-identical repeats still
take priority. See `test-loc-password.R`.

This can remove a warning or change which earlier entry it names. The
resolved URL in the warning still omits the password. Original evidence,
including excerpts and encoded index-child references, can contain the
input verbatim or in recoverable form. This comparison provides no redaction.
The group stays local to the lint. Traversal, discovery and page sampling
still use the shared string and can collapse entries that the lint distinguishes.
Scope checks and fetch policy are unchanged. The duplicate check of a text
sitemap follows the same rules since 2026-12-25 (#138).

## Amendment (2026-12-24, #80)

Decision 1 made both equivalence tiers a `warning`. Severity now says what is
lost (`docs/findings-contract.md` "Severity levels", #80), and Google counts a
duplicate once, so nothing is. Both tiers are `info`. The detection is unchanged.
