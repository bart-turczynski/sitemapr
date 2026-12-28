# sitemapr 0.0.0.9000

First development release: a deterministic toolkit for reading and validating XML, text, and index sitemaps against the Sitemap Protocol 0.9 and related W3C and RFC standards.

## Reading

* `read_sitemap()` reads a sitemap from a URL or a local file (`.xml`, `.txt`, `.gz`, `.tar.gz`) into one tidy tibble row per URL, with list-columns for the image, video, news, and hreflang extensions.
* XML `urlset`/`sitemapindex` and one-URL-per-line text sitemaps are supported, with transparent gzip decompression and bounded, safe local `.tar.gz` extraction.
* XML sitemaps with a long comment or whitespace before the root element, or a non-ASCII root prefix, are no longer read as text (#64).
* A sitemap is no longer refused when a comment before its root has a non-ASCII character between dashes (XML 1.0 §2.5, #90).
* A sitemap behind a comment that starts with `<!-->`, or a DOCTYPE with a `>` in its identifier, is no longer misread, which left an index's children unread (XML 1.0 §2.5, #102).
* A sitemap behind `<!DOCTYPE html>` and a long comment or an entity declaration is now read instead of refused as a web page (#107).
* A sitemap that is cut off after a prefix without a declaration is no longer read as complete on Windows (XML 1.0 §2.1, #128).
* Text or a second root after a sitemap is now an error on Windows too, where a prefix without a declaration hid it (XML 1.0 §2.1, #140).
* A small document of many `<!...>` declarations no longer keeps a read busy for seconds (XML 1.0 §2.8, #112).
* A sitemap with the letters "ustar" at byte 258, as in a URL that ends in "mustard", is no longer taken for a tar archive (#106).
* A sitemap that holds only whitespace is now reported as unsupported instead of read as empty (#64).
* Text sitemap reads keep valid URLs and report each skipped line with invalid UTF-8 (#40).
* Reads, audits and validation now report lines with invalid UTF-8 in text sitemaps inside a `.tar.gz` archive (#55).
* Validation and audits now report encoding problems in XML sitemaps and byte-order marks inside a `.tar.gz` archive (#56).
* Sitemaps with a path over 100 characters in a GNU or PAX `.tar.gz` archive are now read (#57).
* Sitemaps in GNU incremental `.tar.gz` archives no longer get a timestamp in front of their path (#59).
* Sparse sitemaps (`tar --sparse`) inside a `.tar.gz` archive are now read, or reported when their map is invalid (#58).
* Sitemaps with many entries that declare their own namespace, such as `<url xmlns="">`, no longer take quadratic time to read (#60).
* Sitemaps with many image, video, news or hreflang entries no longer take quadratic time to read (#61).
* A text sitemap that fails to decode in a `.tar.gz` archive no longer prevents reading the other members (#22).
* An entry or element inside an XML entity is now reported as not read, not passed over or taken for a missing `<loc>` (#103).
* A sitemap whose DTD has an entity that refers to another entity is now read instead of stopping with an error (XML 1.0 §4.4, #96).
* `read_sitemap()` and `audit_sitemap()` now read the `<pubDate>` of RSS items into `lastmod`, which was empty (RFC 822 §5, #93).
* `audit_sitemap()` no longer lists the URLs of a file compressed twice, which `read_sitemap()` refuses (#98).
* One `<lastmod>` or feed date over 1,000 characters no longer stops the whole sitemap from being read or validated (#91).
* Problem and finding messages now escape control characters in archive member names (#23).
* Reading or checking a sitemap index in a local file now makes web requests (none before): it fetches the sitemaps listed, with all headers and credentials of `policy`; `offline = TRUE` prevents this (#69).
* `offline = TRUE` keeps reads, validation, audits and reports to local files, and reports the children of an index as not read (`INDEX_CHILDREN_NOT_READ`).
* A sitemap index is expanded recursively, cycle-safe and capped, and every child sitemap's rows carry provenance.
* A response header with bytes that are not UTF-8 no longer fails the sitemap it came with (RFC 9110 §5.5, #68).
* A child URL without a host no longer triggers a false cycle when several sitemap indexes list it (#12).
* Long non-ASCII child URLs no longer break index reads in non-UTF-8 locales (#50).
* `max_active` in `read_sitemap()`, `audit_sitemap()`, `discover_sitemaps()` and `request_policy()` fetches up to 100 sitemaps of an index at once (#73).
* A sitemap that a redirect, a second index or robots.txt also leads to is read once; its other rows in the tree say `already-read` (#150).
* XML parsing is XXE-safe: external entities are never expanded.
* Sitemap and page fetches consistently refuse URLs with embedded credentials.
* Custom headers now go only to the site you named, or to all sites in a local file; others get those in `carry`, and the result names any held back (#115).
* RSS and Atom feeds ignore foreign elements when selecting entries, URLs and dates (#47).
* Windows drive-letter and UNC paths are recognized as local files on every platform, so a missing one fails as a missing file rather than an invalid URL.
* Case folding is ASCII-only, so scheme, host, header and hreflang matching survives a Turkish or Azeri locale (SITE-rkstwdsr).
* Each warning of the XML parser, such as an undeclared prefix, is now given once per read, validation or audit, not up to four times (#109).
* An address or setting that is not valid UTF-8 now stops with one error on every R version, which does not quote it (#126).
* A local file whose name from `list.files()` has characters outside ASCII no longer ends a validation or an audit in an internal error (#126).
* An error, a probe, a report title or a failed fetch no longer shows the login in an address that was refused or cannot be read (#126).
* A refused address no longer shows its user name, which can be a token: results have `https://redacted:@site.test/` instead (#145).
* A login in a `Sitemap:` line of robots.txt, or behind another address, is no longer shown in a tree, a problem or an error (#172).
* Printing a `request_policy()` or a login no longer shows the password, the token or the values of headers (#134).
* An address with a slip in its scheme, such as `https:/example.com`, is now an error; it was read as the host `https` (#126).
* In a session in the C locale, text in UTF-8 that you pass, such as `robots_txt`, keeps its characters outside ASCII (#129).
* A bad `limits`, `index_limits` or `policy` now stops a call before the first source; audits reported every source as unreachable, and calls on local files ignored it (#104).
* `fetch_limits()` takes a `max_bytes` of 2 GB or more (#104).
* An unexpected internal error now ends a read, validation or audit with the class `sitemapr_internal_error`, where some calls reported `FETCH_FAILED` (#68).
* Every error that sitemapr raises has the class `sitemapr_error` and a class for its cause, listed in `?sitemapr_conditions` (#146).
* `sitemap_problems()` and `sitemap_sources()` replace `problems()`, a name that `readr` has too, and `sources()`; they always return a tibble (#156).
* Loading sitemapr no longer changes the cache limit that you set in rurl (#156).
* Settings that come after `...`, such as `limits`, need their name, and a misspelled argument is an error (#148).
* A setting that would have no effect, such as `page_sample` without `inspect_pages`, is an error (#148).
* `read_sitemap()`, `validate_sitemap()` and their relatives in the singular take one source; the plural functions take one or more and never stop for one that fails (#147).
* `options(sitemapr.max_sources = )` raises the limit of 25 sources in one call (#147).
* An argument that takes one of a few words, such as `mode` or `from`, now needs the whole word: `from = "site"` is an error (#146).
* An address without a scheme that has no such file and no such host now says both; `./`, `../` and `~` always mean a file (#146).
* A limit set with `setTimeLimit()` now ends the call in every step of sitemapr's; some took it for a fault of the sitemap and went on (#133).
* With `options(warn = 2)`, a sitemap below an index that answers 404 keeps its status in the result (#171).
* Batched reads and audits file a source that fails to parse (bad XML, an unsupported root, a UTF-16 or UTF-32 text BOM) as a classification problem, and an empty archive as decompression.
* In a sitemap whose root is in the sitemaps.org namespace, a foreign `<x:loc>` or other core-named element is never read, fetched or inspected (SITE-mhpogeou).
* A sitemap sent with a wrong `Content-Encoding` header is now reported as that, not as a failed connection (RFC 9110 §8.4, #143).
* Text in front of a sitemap's markup is now refused, where each line of the file was read as a URL (#152).
* A byte-order mark now wins over the XML declaration with every version of libxml2 (RFC 7303 §3.2, #152).
* A `<url>` or `<sitemap>` outside its place, and a feed entry without a link, are now reported instead of lost without a word (#152).
* A damaged gzip member no longer ends the read of a `.tar.gz` archive (#152).
* An address of many thousands of characters no longer keeps a call busy for minutes (#151).

## Validation

* `validate_sitemap()` returns a stable, deterministic findings tibble, one row per issue with a `code`, `severity`, and `layer`.
* A text sitemap checked directly now gets the address rules it gets through an index, such as scope, escaping and fragments, by line (#138).
* Severity now says what is lost: an `error` is something listed that won't be used, and 15 codes changed level (#80).
* A sitemap that an index lists now gets the same encoding findings as when it is submitted alone (#70).
* The 50 MB limit on the uncompressed size now also applies to indexes, text sitemaps, compressed index children and each sitemap in an archive (sitemaps.org protocol, #67).
* Schema validation (Layer C) runs against bundled XSD profiles for the core protocol and the image, video, news, pagemap, and xhtml-hreflang extensions.
* Schema validation now reports unknown namespace URIs containing apostrophes (#48).
* Protocol validation (Layer D) checks `<loc>` URL rules, encoding conformance, counts, field values, hreflang tokens, extension fields, and text-sitemap lines.
* Hreflang cluster findings flag a missing self-reference, a non-reciprocal return link, and inconsistent language annotations across the corpus.
* `HREFLANG_INCONSISTENT_LANGUAGE` no longer fires when `x-default`, or one region of the same language, shares a language's URL (Google's hreflang documentation, #97).
* Hreflang links and dates inside an XML entity, which are not read, no longer cause findings such as `HREFLANG_NON_RECIPROCAL` (#114).
* Validating a large sitemap with a finding on most entries, such as date-only `<lastmod>` values, is much faster (#75).
* Validating a large sitemap with hreflang links is much faster (#76).
* Validation checks hreflang tokens over 10,000 bytes for duplicates without aborting (#38).
* On R 4.1.0, hreflang checks and audit comparisons no longer take a missing value for the text "NA" (#167).
* `mode = "non-strict"` drops strict-only findings.
* `validate_sitemap()` names the final URL of a corrupt gzip file behind a redirect, and `audit_sitemap()` refuses a fetched `.tar.gz` in the words of `read_sitemap()` (#101).
* RSS and Atom feeds are read and checked like sitemaps; under the rules of Yandex they are reported as not supported.
* Sitemap, news and Atom dates are now read and accepted in exactly the six W3C forms, so `2024`, `2024-05` and a time without seconds are valid (W3C NOTE-datetime, #92).
* A correct `<pubDate>` in an RSS feed no longer gives `PROTOCOL_LASTMOD_INVALID` (RFC 822 §5, #87).
* An index URL containing "cycle" is no longer reported as `INDEX_CYCLE_DETECTED` (#62).
* A sitemap that two indexes list, or that a redirect leads to as well, is no longer reported as `INDEX_CYCLE_DETECTED` (#154).
* Yandex validation now flags RSS and Atom feeds listed in sitemap indexes as unsupported (#35).
* URL identity follows the WHATWG URL standard under any installed rurl, so `/a%2Fb`, `/a//b` and `/a/b` are distinct keys, not a false `PROTOCOL_URL_EQUIVALENT`.
* A stray `%` in a path now keeps `/%%32%30` and `/%20` distinct in URL keys and fetch targets (RFC 3986 §6.2.2.2).
* A malformed query escape such as `%zz` keeps its case in URL keys and in requested, redirect and final URLs under any installed rurl, so `%zz` and `%ZZ` are not `PROTOCOL_URL_EQUIVALENT`.
* URL keys now keep `us%zz` and `us%ZZ` distinct but treat `us%7e` and `us%7E` as the same user name (RFC 3986 §6.2.2.1, #21).
* XML validation now distinguishes `<loc>` URLs with different passwords when checking for equivalent entries.
* A missing or unreadable local file given as the only source is a `sitemapr_local_read_error` that names the path; with several sources it is a `FETCH_FAILED` finding.
* An XML sitemap or index child that is not well-formed now reports `UNSUPPORTED_FORMAT` instead of `FETCH_FAILED` or nothing, and `validate_sitemap()` no longer aborts on it.
* An index child that fails to parse (HTML, another root, a corrupt gzip or one over the ceiling, an empty or binary body) gets the finding it gets when submitted alone.
* Index validation and audits now report text sitemap decoding failures (#28).
* Relative child URLs in sitemap indexes no longer trigger false cross-site warnings (#37).
* Audits and batched validation no longer report empty archives or text decoding errors as fetch failures (#19).
* A `.tar.gz` member that is not well-formed XML, or whose name is not valid UTF-8, is skipped and reported alone; the other members are still read and validated.
* `validate_sitemap()` reports invalid tar member sizes as `UNSUPPORTED_MALFORMED_ARCHIVE` (#24).
* `DECOMPRESS_NOT_SITEMAP` now percent-encodes archive member paths in `subject_ref` (RFC 3986 §2.1, #20).
* An entry with no usable `<loc>` now reports `PROTOCOL_LOC_MISSING`, and a problem when read, audited or probed (sitemaps.org protocol, #49).
* An image without a usable absolute address now reports `PROTOCOL_IMAGE_FIELD_INVALID` (#78).
* A video or news entry without a required field now reports `PROTOCOL_VIDEO_FIELD_INVALID` or `PROTOCOL_NEWS_FIELD_INVALID` (#78).
* An entry with a second `<loc>` now reports `PROTOCOL_LOC_MULTIPLE`, since only the first address is read (sitemaps.org protocol, #78).
* An index child with a missing, empty or blank `<loc>` is reported, not an error: its problem names the index, and in a nested index it is `SCHEMA_INVALID`.
* A `SCHEMA_INVALID` finding now says what is wrong with the tag, such as its place, a missing tag or a value that is too long (#139).
* A very long wrong value that is not ASCII no longer stops the schema check with an error (#144).
* The schema check now works from a library whose path has a space, an accent or a `%`; each sitemap with extensions was invalid there (#157).
* Each sitemap in a `.tar.gz` archive is now validated on its own, so two of 30,000 URLs no longer exceed the limit of one (#152).
* Links to mobile pages, `hreflang="EN"` and `zh` beside `zh-Hans` no longer give hreflang errors or warnings (Google's hreflang documentation, #153).
* Video addresses that cannot be used, the hreflang regions `UK`, `EU` and `UN`, and news dates without a day are now reported (#153).
* The schema check now also covers the sitemaps below an index and in a `.tar.gz` archive, which could pass unchecked (#155).
* Hreflang findings no longer depend on the locale of the session (#155).
* `PROTOCOL_URL_OUT_OF_SCOPE` now says which part of the address differs, with advice for it (#154).
* An index with more than 50,000 entries is now reported also when some are repeated or `index_limits()` allows more (sitemaps.org protocol, #154).
* A `<loc>` or text line with an out-of-range or non-numeric port reports `PROTOCOL_URL_BAD_PORT`; hosts like `localhost` are accepted on both parse paths, the fast one reporting `ok-fast`, not a full classification.
* A `<loc>`, text line or index child over 10,000 bytes is reported as too long and checked for duplicates, instead of aborting validation or reading.

## Page and robots checking (Layer E)

* `check_robots`, `inspect_pages`, `collect`, `use_robots`, `use_known_paths` and `retry_on_failure` must be `TRUE` or `FALSE`; another value, such as `1`, once meant `FALSE` (#111).
* The robots check now follows the `safety_level`, `fetch_allow_ranges` and User-Agent of the call, where it always used its own (#125).
* The robots check needs `robotstxtr` 0.4.0 or later, and is skipped with a warning when an older one is installed (#125).
* `ROBOTS_HEADER_HELD_BACK` names the login and headers the robots check did not send; after a 401 or 403 it uses the file an audit read with them (#125).
* A call that checks robots.txt now requests it once per origin, not again for each source and each child of an index (#113).
* The robots check decides all addresses on a site together, so a large sitemap takes far less time (#135).
* The robots check now asks about an address as it is requested, so `/%62` is under a rule for `/b` (RFC 9309 §2.2.2, #160).
* `check_robots` in `validate_sitemap()` and `validate_sitemaps()` opts into checking the advertised URLs against the host's `robots.txt`, as `robots_user_agent` (`"*"` by default).
* `validate_sitemap_robots()` and `validate_sitemaps_robots()` run that check under a `robots_context()`, with engine presets from `robots_context_preset()` (ADR-009).
* `validate_sitemap_ruleset(x, sitemap_ruleset, robots_context =)` selects both engine-aware axes in a single call, and passing both `robots_context` and `robots_user_agent` is an error.
* Under an engine's rules, audits and `validate_sitemap_ruleset()` now check robots.txt for its own crawler, such as Googlebot, unless you name one; the message of a blocked URL names the group used (#137).
* A matcher backend `robotstxtr` reports as unavailable yields `ROBOTS_INDETERMINATE` for every URL rather than a guessed allow.
* `ROBOTS_INDETERMINATE` now gives the HTTP status or the failure that left the question open (#154).
* `robots_context()` rejects a product token its matcher backend does not accept, which needs `robotstxtr`.
* `robots_context()`, and `robots_user_agent` when checking robots, take only `"*"` or an RFC 9309 identifier: `"Googlebot/2.1"` is an error, and `"*"` still reads the `*` group.
* `inspect_pages` opts into budgeted, deterministically sampled page inspection of transport outcome, canonical, `noindex` signals, and hreflang reciprocity, under eleven `page`-layer codes.
* Page inspection now reads canonical and hreflang tags whose `rel` holds several words (HTML §4.2.4, #74).
* Page inspection now reads addresses, `<base>` and the encoding of a page as a browser does (WHATWG URL, #159).
* Under `google`, a `noindex` for `googlebot-news`, `googlebot-image` or an unknown crawler no longer counts as one for Google Search (Google's robots meta tag documentation, #154).
* `page_mode`, `page_sample`, `page_limits` and `page_user_agent` control page inspection, which always fetches sequentially (ADR-008).
* `page_limits()` sets how much a page inspection reads; `page_sample = 100` now inspects 100 pages, where it stopped at 50 (#148).
* `INSPECTION_SAMPLE_CAP_HIT` and `INSPECTION_FULL_CAP_HIT` (info) say that a limit ended a page inspection early (#148).
* Both checks default to `FALSE`, and with them off the result is identical to a call without them.
* A run with `inspect_pages = TRUE` carries a `page_coverage` attribute reporting what was actually covered and which caps bit.

## Discovery

* `discover_sitemaps()` discovers a site's sitemaps from a root URL as a tree of accepted and rejected candidates.
* An unexpected internal error in `discover_sitemaps()` or `discover_sitemaps_from_bytes()` now ends the call, where some calls reported an unreadable sitemap (#108).
* Candidates come from robots.txt `Sitemap:` directives, explicit seeds, and an ordered catalog of guessed paths; `discover_sitemaps_from_bytes()` classifies an already-fetched document (ADR-006).
* `audit_sitemap(from = "root")` now says why it read nothing from a site that was refused, asked for a login or did not answer (#125).
* `audit_sitemap(from = "root")` audits a site from its root: a robots-declared sitemap that fails becomes a finding naming the robots.txt, and a recognized guess is audited (ADR-012).
* An invalid UTF-8 line in a site's `robots.txt` no longer hides its `Sitemap:` directives (#54).
* `discover_sitemaps()` now reads an index that lists itself once, not twice, when its address redirects (#116).
* A comment after an address in robots.txt is no longer read as part of the address (RFC 9309 §2.2, #150).
* `discover_sitemaps(from = "sitemap")` also reads a local file (#146).
* `discover_sitemaps()` now says `rejected` and `unparseable` for a web page at the address of a sitemap, not `accepted` (#150).
* From the root of a site, all sitemaps that robots.txt names are read, not the first 50; `index_limits()` holds for the whole site, and `discovery_limits()` is gone (#150).
* A site given without a scheme that only answers over `http://` is now read from its root too (#150).
* `discover_sitemaps_from_bytes()` now reads text that R holds as Latin-1, and adds the `https://` that `source_url` may lack (#152).
* Root audits keep the declaring `robots.txt` in fetch failures even when an index also lists the sitemap (#31).
* Set `coverage = TRUE` when capturing and comparing audits to distinguish confirmed absence from unobserved URLs.
* `DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST` (info) notes a robots.txt that declares a sitemap on another host.
* `discover_sitemaps(robots_txt =)` checks the sitemaps a robots.txt text you supply declares, such as a draft not yet deployed, without fetching the site's own.
* `probe_url()` reports what a single URL is without expanding it, and returns fetch or parse failures in a `sitemapr_probe` record rather than raising them.

## Resource bounds

* An index that lists thousands of sitemaps is now read, validated and audited in seconds, not minutes (#136).
* `index_limits()` now caps a traversal by default at 50 000 sitemaps and 25 000 000 URLs, returning a partial result with an `INDEX_TOTAL_*_EXCEEDED` finding; pass `Inf` to opt out.
* `max_total_sitemaps` now also counts the sitemaps that give no answer, so a dead host no longer costs thousands of requests (#151).
* `?sitemapr-options` lists all options, and a bad value is now an error before anything is read (#158).
* Each finding code contributes at most 100 rows to a report, the rest counted in one `REPORT_TRUNCATED` row; set `options(sitemapr.max_findings_per_code = )` to change it.
* A capped finding code's total now counts every source of the call, in any order (#63).
* `sitemapr.max_findings_per_code` below 1 is now refused, since the report then showed failed checks as passed (#89).
* Robots findings are built in one vectorized pass, so a high-cardinality robots result is much faster.
* The hreflang graph skips rows with no alternates, so a large sitemap without hreflang validates much faster.
* A truncated, crafted, or size-mismatched `.gz` sitemap fails with the classed decompression error instead of exhausting memory or hanging R.
* Fetches now follow 20 redirects by default, not 5; a robots.txt still gets 5 (RFC 9309 §2.3.1.2, #81).
* A sitemap or page behind more than the 10 redirects Google follows is now an error, `FETCH_REDIRECT_LIMIT` or `PAGE_REDIRECT_CHAIN`, and is still checked when reached.
* `fetch_limits(timeout =)` now bounds a whole redirect chain, its connections and first-hop retries, rounded up to whole seconds; see `fetch_limits()` (ADR-013).
* One silent address of a host no longer uses up the whole `fetch_limits(timeout =)`: the next one gets its turn (#162).
* A response whose header section exceeds 128 fields or 16 KiB is now refused as `sitemapr_header_ceiling`, reported as `FETCH_FAILED`.

## Per-engine rulesets

* `audit_sitemap(checks =)` adds the rules of Google, Bing or Yandex and the robots.txt check to one audit; `audit_findings(ruleset =)` gives one engine's findings (#83).
* `validate_sitemap_ruleset()` and `validate_sitemaps_ruleset()` validate under a named engine's rules via `sitemap_ruleset`, enumerated by `sitemap_rulesets()` (ADR-009).
* `validate_sitemap_ruleset(context =)` rejects anything that is not a `ruleset_context()`.
* An engine ruleset adds four columns, `ruleset`, `ruleset_revision`, `context`, and `provenance`; a baseline call keeps the ten-column schema unchanged.
* `provenance` is `documented` for an invalid `lastmod` under Google rules and `advisory` for an invalid `changefreq` under Yandex rules (#79).
* A URL with escapes that are not UTF-8, such as `caf%E9`, no longer stops a Yandex check (RFC 3986 §2.1, #94).
* Yandex rules now allow a `lastmod`, `changefreq` or `priority` of exactly 100 bytes (#88).
* `provenance` tags whether a finding is an executable verdict or diagnostic only.
* `ruleset_context()` and `ruleset_context_child()` build the per-source context axes a finding is evaluated under.
* `ruleset_context_gsc()` and `ruleset_context_robots()` are presets over `ruleset_context()` for Search Console and `robots.txt` submissions.
* **Breaking:** `subject_ref` keeps the document's own scheme, percent-encodes fragment URLs, and numbers `#index-child` refs; refs persisted in the old `sitemap://` form need migrating.
* `ENCODING_NOT_UTF8` reports a sitemap that is not UTF-8, judged from its encoding signals, and `ENCODING_BOM_DETECTED` reports a byte-order mark.
* `ruleset_revision()` returns a ruleset's published revision string.
* `sitemap_contract()` reports the findings-contract generation, the registry revision, and the supported `sitemap-validator` and `robotstxtr` version ranges (ADR-009).
* `sitemap_contract()$registry_revision` may carry a `.N` suffix (`2026-12-15.2`) for a second registry change on one day; compare the suffix numerically.
* Three Yandex-only codes ship: `PROTOCOL_URL_DECODED_TOO_LONG`, `PROTOCOL_TAG_DATA_LIMIT_EXCEEDED`, and `ENGINE_UNSUPPORTED_SITEMAP_FORMAT`.
* Under `google`, a listed sitemap on another site, in or below the index's folder, that your cross-site submission covers is no longer `INDEX_CHILD_OUT_OF_SCOPE` (Google, "large sitemaps", #120).
* `ruleset_context_gsc()` takes several properties, matches `sc-domain:` and folder properties as Google does, and refuses any other text (#132).
* Under `google`, `ruleset_context_robots()` no longer lets a sitemap list pages above its own folder on its own site (Google, "build a sitemap", #121).

## Reporting

* Messages now show control characters in an address or a value percent-encoded; printed, they could change what a terminal shows (#141).
* `report_sitemap(audit =)` now covers several engines in one report: each finding names its rules, and a table shows where the engines disagree (#84).
* `compare_sitemap_audits()` no longer reports every finding as changed when two audits were made with different settings, but shows which settings differ (#82).
* `compare_sitemap_audits()` reports a problem at another severity as changed, and counts equal findings.
* `compare_sitemap_audits()` no longer lists findings that only the 100-row limit moved, and compares streamed audits; see `unlisted` (#155).
* `compare_sitemap_audits()` now sees a link whose `hreflang` or other attribute changed.
* `report_sitemap()`, and `print()` and `summary()` of an audit, give real totals or say "not known"; the report marks sitemaps that were not read (#155).
* `report_sitemap()` reads its source once, not twice, and not at all when given `urls` or `findings`; other tables are refused (#155).
* The HTML report says "No errors", with a count of the lesser findings, instead of "Valid" (#80).
* Severity colors in the HTML report are readable in dark mode (WCAG 2.2, 1.4.3, #119).
* The report's **Checks** table lists checks in the same order in every locale (#95).
* Reports show page scope and `lastmod` checks by source and explain how to fix invalid dates.
* Validation and reports no longer list `PROTOCOL_LASTMOD_LOOKS_GENERATED`, a check that never ran (#71).
* `report_sitemap()` now renders each finding's remediation hint, context, ruleset and provenance, with diagnostic provenance visually distinct (ADR-009).
* The report's **Checks** section gives each check one of five verdicts: passed, reported an issue, partly checked, not applicable or not run, with the reason (#63).
* A check that missed some input is no longer listed as passed, and one with nothing to look at is now "not applicable" (#63).
* URL and text checks are no longer listed as passed for an archive that holds a text sitemap named `.xml`, which is not read (#99).
* Printed audits and reports name the checks that were not requested and the call that adds them (#63).
* A new **Recommendations** section flags absent or stale `lastmod`, ignored `priority` and `changefreq`, and documents nearing protocol size bounds.
* `report_sitemap()` links a URL only when its scheme is `http` or `https`; any other value shows as plain text.
* The findings tibble may carry a `layers_run` attribute naming layers that ran without leaving rows, such as `"robots"` and `"schema"`.
* `report_sitemap()` no longer takes minutes to list the checks of an index with thousands of sitemaps (#100).

## Network safety

* Every request, each redirect hop included, now goes through the `ssrfr` guard, which makes the checks below (ADR-013).
* A refused request now gives a `reason_code` in findings, trees, `sitemap_problems()` and `probe_url()`; the message names the host and the finding has a hint (#125).
* `probe_url()` now gives the status of an answer whose body is over `max_bytes` (#173).
* `sitemap_problems()` of an audit or a tree now lists a robots.txt that was refused, which left the sitemaps it names out without a word (#125).
* A refusal's `reason` can now also be `userinfo`, `port`, `parse`, `multicast`, or `reserved`.
* An `https` sitemap that redirects to `http` is now refused as `sitemapr_scheme_downgrade`, also a `sitemapr_ssrf_blocked`, rather than followed.
* A sitemap or index child the guard refuses now reports `FETCH_SSRF_BLOCKED` rather than `FETCH_FAILED`, and a refused child's tree row says `blocked` (ADR-013).
* An index child that fails to fetch now reports `FETCH_FAILED`, so the report no longer lists that check as passed.
* An index child that times out or exceeds the body ceiling now reports `FETCH_TIMEOUT` or `FETCH_BODY_CEILING_EXCEEDED` instead of `FETCH_FAILED`.
* `probe_url()` no longer takes `ssrf_guard`: the guard cannot be switched off (ADR-013).
* A connection failure now raises `sitemapr_transport_error` and reports `FETCH_FAILED`; only a timeout reports `FETCH_TIMEOUT`.
* An SSRF guard blocks requests to private, loopback, link-local, and cloud-metadata addresses, including NAT64, IPv4-translated, and IPv4-compatible IPv6 embeddings.
* The guard also decodes 6to4, Teredo, and ISATAP addresses and classifies the IPv4 address each one wraps.
* An IPv6 literal that does not expand to 8 hextets is refused as `malformed-address`.
* The guard decides IPv6 unspecified and loopback addresses by value, so every spelling of `::1` and `::` is caught (SITE-vovtwvuh).
* The guard decides IPv6 link-local and AWS metadata addresses by value, so leading-zero spellings agree (SITE-mhfmtdxa).
* The guard blocks more spellings of the GCP metadata host, including a trailing dot, the bare `metadata`, and UTS #46 equivalents (SITE-rafvyfvp).
* The guard fails closed on hosts it cannot parse and blocks further cloud-metadata endpoints (SITE-jtluuybg).
* The guard refuses short, mixed and escaped IPv4 spellings such as `127.1`, `0x7f.1` and `1.2.%33` as `numeric-literal` (WHATWG URL, host parsing).
* The guard refuses a URL with a backslash in its authority, which WHATWG and libcurl split differently (RFC 3986 §3.2).

## Request customization

* `request_policy()`, accepted as `policy` by every reading, validation, and discovery entry point, sets headers, auth, retry, and throttling.
* **Breaking:** `request_policy()` no longer takes `proxy`, `tls`, or `prepare`, and `request_proxy()` is removed (ADR-013).
* A request policy cannot override the per-hop SSRF guard, redirect control, or non-2xx error policy.
* A `User-Agent` in `request_policy(headers =)` sets the request's User-Agent; transport-owned headers such as `Host` are rejected.
* A redirect to another origin, and the `http` retry of a URL given without a scheme, carry no `auth`, `Authorization`, `Proxy-Authorization` or `Cookie` header from the request policy (SITE-vquagswr).
* A redirect to another origin also drops every other policy header unless `request_policy(carry =)` names it, and a chain returning to the first origin does not get them back (ADR-013).
* `request_policy()` now refuses an invalid header name or value, a metadata-service header, or a malformed `User-Agent` when it is built.
* `request_policy(safety_level = "crawler")` follows an `https` to `http` redirect as an ordinary hop; the default `"strict"` refuses it (ADR-013).
* `request_policy(fetch_allow_ranges =)` lets a fetch reach private addresses in the CIDR ranges it lists, never a cloud-metadata endpoint (ADR-013).
* 300, 304 and 305 responses are no longer followed as redirects.
* A 401 or 407 after a redirect that left the first origin now says the policy's credentials were not sent.
* A sitemap index child or a robots.txt `Sitemap:` URL on another origin than the URL passed is fetched without those credentials too.
* With `inspect_pages = TRUE`, a page carries those credentials only when it shares an origin with the URL passed whose sitemap lists it; every page a local sitemap file lists keeps them.
* `request_throttle()` now also spaces an index from its first child, and one source of a call from the next, and them from the pages it inspects (#122).
* `request_throttle()` now counts its interval from the end of one request to the start of the next, so a slow connection no longer shortens it (#142).
* The note about held-back headers now also names a site that answered only before a retry or with too large a body, and the first site when a redirect returns to it (#123).
* `request_retry(backoff_min = 0)` works past 1,024 tries (#124).

## Requirements

* sitemapr requires R >= 4.1.0, as its dependency `ssrfr` does.
* `httr2` moves from Imports to Suggests; every fetch now goes through `ssrfr` >= 1.1.0, installed from GitLab until it reaches CRAN.
* `rurl` now resolves from CRAN, at `rurl` >= 3.0.1 (SITE-ieajhiee).
