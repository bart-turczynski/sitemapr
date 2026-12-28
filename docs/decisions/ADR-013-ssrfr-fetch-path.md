# ADR-013: One fetch path through ssrfr, and the no-restore credential rule

- Status: Accepted (2026-11-19)
- Date: 2026-12-02
- Deciders: Bart Turczyński. The owner's answers of 2026-11-15 cover §1-5,
  except §1's condition-class mapping, §3's ssrfr pin facts and §4's timeout
  rounding, which come from the spec and the fit study. On 2026-11-19 the owner
  accepted §6 and §1's one-merge rule, walked through with Claude, with Codex
  consulted independently and agreeing. The owner decided §7 on 2026-12-02,
  confirming the 2026-11-17 scout recommendation, and reversed its answer on
  2026-12-25 (seor ADR 0016; the dated note in §7).
- Supersedes (in part): ADR-003 §1-4 (see "What ADR-003 keeps")
- Amends: ADR-009 §3, ADR-010 §3, and ADR-011 §1, Context and Consequences
  (once SITE-oxymkxdw lands, the downgrade refusal holds under sitemapr
  `safety_level = "strict"` only; how a crawler address-class refusal is
  reported is open; §3)
- Related: `docs/decisions/ADR-003-network-safety-policy.md`,
  `docs/decisions/ADR-008-bounded-concurrency-semantics.md` (§0),
  `docs/decisions/ADR-009-per-engine-validation-profiles.md` (§3),
  `docs/decisions/ADR-010-page-inspection.md` (§2, §3),
  `docs/decisions/ADR-011-robots-safety-level-and-cut-file-meaning.md`
  (answers its first revisit condition, §7),
  robotstxtr `design/adr/0001-safety-level-vs-engine-ruleset.md` (§1-3, §6),
  ssrfr `design/specs/ssrfr-v1.md` (§2.3, §5.0, §5.3, INV-5, INV-8),
  SSRF-riozjtgw (the fit study and full mapping),
  SITE-nqjznbyx (the shared spec, with the owner's answers),
  SITE-xkwgnwar (this ADR), SITE-xxfycdgc (the transport switch),
  SITE-oxymkxdw (`safety_level`, `fetch_allow_ranges`, refused reporting),
  SITE-vquagswr (the credential restore §6 reverses)

---

## Context

sitemapr fetches through its own hop loops on `httr2`, with a structural guard
vendored in `R/ssrf.R` (ADR-003 §1-2). ADR-003's last revisit condition
expected this to change: once a dependency on `ssrfr` is viable, the vendored
matcher is replaced rather than kept in sync by hand (SITE-yeozymry).

The fit study SSRF-riozjtgw (2026-10-21) mapped every sitemapr fetch onto
ssrfr's per-hop `ssrf_prepare_hop()` and `ssrf_fetch()`. The full mapping is in
that issue's comments, and SITE-nqjznbyx carries a condensed spec. Three
request-policy fields, `proxy`, `tls` and `prepare`, have no counterpart in
ssrfr, and the switch changes what `fetch_limits(timeout)` and `max_active`
mean. The owner answered the design questions on 2026-11-15. The switch happens
before sitemapr's first CRAN submission, with ssrfr pinned until CRAN serves it
(owner, 2026-11-15). A fourth answer, on who merges, is process and is not
recorded here.

A scout of the work (2026-11-17) found one difference the questions had not
covered. ssrfr cannot restore credentials on a redirect hop that returns to the
first origin, while sitemapr did before the switch (SITE-vquagswr). The owner accepted
ssrfr's rule on 2026-11-19 (§6).

This ADR records decisions. SITE-xxfycdgc built §1, §2, §4, §5 and §6 and
merged on 2026-12-02 (!130, merge 62a947b); the items it left open are closed
below with dated notes. SITE-oxymkxdw builds §3, and until it lands sitemapr has
no `safety_level` or `fetch_allow_ranges`.

---

## Decision

### 1. One fetch path, through ssrfr

Every fetch sitemapr makes itself will go through ssrfr, hop by hop: sitemap
documents, index children, inspected pages, `probe_url()`, the guessed-path
discovery candidates and the discovery robots.txt. There is to be no unguarded
path (owner, 2026-11-15). The guard, the per-hop revalidation and the transport
hardening become ssrfr's. SITE-xxfycdgc removes the `httr2` hop loops and all
of `R/ssrf.R`, which meets ADR-003's last revisit condition.

The owner's principle: "ssrfr secures the fetch, and where security would
break a standard, that one rule is relaxed (the crawler level), not the whole
guard" (owner, 2026-11-15).

Removing the old options and switching transport land in one merge, so `main`
never holds an unguarded or half-switched path (owner, 2026-11-19).

`request_policy()` keeps `headers`, `auth`, `retry`, `throttle` and
`max_active` (owner, 2026-11-15). The robots facts are not part of this switch.
sitemapr's `R/robots-facts.R` calls robotstxtr's `robots_evaluate_url_v1()`,
which already acquires through ssrfr, so the robots facts switch with
robotstxtr (SITE-nqjznbyx).

The condition classes that callers and sitemapr's own handlers rely on stay.
The mapping re-raises an ssrfr refusal as `sitemapr_ssrf_blocked` (with
`reason` and `url`), a `downgrade` refusal as `sitemapr_scheme_downgrade`, an
over-budget redirect as `sitemapr_redirect_limit`, a `response-too-large`
failure as `sitemapr_body_ceiling`, and the `timeout` cause as
`sitemapr_timeout` (SITE-nqjznbyx, Mapping). `fetch_failure_code()`
(`R/validate-sitemap.R`) turns `sitemapr_body_ceiling` into
`FETCH_BODY_CEILING_EXCEEDED` and `sitemapr_timeout` into `FETCH_TIMEOUT`.

Closed 2026-12-02 (SITE-xxfycdgc, !130): the other transport causes. Before the switch every
connection-level failure raised `sitemapr_timeout`, so it reported
`FETCH_TIMEOUT`. Now only ssrfr's `timeout` cause does; every other cause
raises `sitemapr_transport_error` (`fetch_abort_failure()` in `R/fetch.R`),
which `fetch_failure_code()` (`R/validate-sitemap.R`) reports as
`FETCH_FAILED`, and page inspection as `transport_fail`. A header section over
ssrfr's limits (its field count or bytes) raises `sitemapr_header_ceiling`, a
subclass of `sitemapr_transport_error`, so it is `FETCH_FAILED` too; unlike
the other transport causes, it does not start the inferred-https retry on
http, since a response did arrive (`fetch_connection_failure()`). A body that
does not fit its `Content-Encoding` (ssrfr's check `content-coding`) raises
`sitemapr_content_coding`, which is treated the same way and carries the HTTP
status where ssrfr gives it. With a status of 400 or above it is that error
answer and no condition, as nothing reads its body (#143).

Closed 2026-12-02 (SITE-xxfycdgc, !130): a downgrade refusal is reported as refused.
`sitemapr_scheme_downgrade` inherits from `sitemapr_ssrf_blocked`
(`fetch_abort_refusal()`), so discovery (`R/discovery.R`) and seed
(`R/seed.R`) file it with reason `blocked`, and page inspection maps it to
`safety_refused`. `probe_remote()` (`R/probe.R`) no longer aborts on it: it
catches it with the other fetch failures and returns a `fetch_error` record,
which does not tell a block apart from them.

Closed 2026-12-02 (SITE-xxfycdgc, !130): the followed redirect statuses are the Fetch
Standard's, 301, 302, 303, 307 and 308, with exactly one `Location` field
(`fetch_followed_statuses`, `fetch_redirect_target()`). 300, 304 and 305 are no
longer followed: like a 3xx without `Location`, they end the chain as a
terminal non-2xx response.

### 2. Removed before the first release

`request_policy(proxy = , tls = , prepare = )`, `request_proxy()` and
`ssrf_guard = FALSE` are removed before the first release, with no deprecation
cycle, since there are no users (owner, 2026-11-15).

No sitemap standard reviewed needs a proxy, a TLS bypass or a request hook:
the sitemaps.org protocol, RFC 9309's optional Sitemap extension, and Google's
and Bing's guidance. sitemaps.org's non-default ports
(`http://www.example.com:100/`) and http sitemaps stay covered by
`allow_ports = 1:65535` and ssrfr's http starting URLs. Corporate-proxy-only and
broken-certificate sites are knowingly out of scope. If they matter later, the
support goes into ssrfr (owner, 2026-11-15).

ADR-003 §1 justified `ssrf_guard = FALSE` by "scanning a private staging server
from inside the same network". That use moves to `fetch_allow_ranges` (§3).

### 3. `safety_level` and `fetch_allow_ranges`, after robotstxtr ADR 0001

sitemapr adopts robotstxtr's safety model (owner, 2026-11-15):

- **`safety_level`**, `"strict"` (the default) or `"crawler"`. `"crawler"` sets
  ssrfr's `allow_downgrade = TRUE`: an https to http redirect is an ordinary
  hop. ssrfr checks the downgrade target like every other hop (ssrfr-v1.md
  §5.3), and under INV-8 an https to http hop is always cross-origin, so
  credentials are dropped on it.
- **`fetch_allow_ranges`**, a character vector of CIDR ranges passed to ssrfr's
  `allow_ranges`, as in robotstxtr ADR 0001 §6. A caller who must reach one known
  internal host names its range.
- **A fetch that policy refuses is reported as refused**, distinct from an
  invalid sitemap (owner, 2026-11-15). The registry row for it,
  `FETCH_SSRF_BLOCKED`, is `validator-only` today (`docs/findings-registry.csv`,
  `docs/findings-contract.md`), and no code in `R/` emits it. SITE-oxymkxdw has
  to activate it: an emitter, and a change of the row's status. A refused
  inspected page already reports `PAGE_SSRF_BLOCKED` (ADR-010 §3).

Unlike robotstxtr, sitemapr removes `ssrf_guard` outright rather than
deprecating it (§2).

**The strict default refuses downgrades sitemapr followed before the
switch.** Before SITE-xxfycdgc only the page path refused an https to http
redirect (`page_hop_is_downgrade()` in `R/fetch.R`). `fetch_follow()`, which
fetches sitemap documents, index children, `probe_url()`, discovery candidates
and the discovery robots.txt, followed it, and so did the batch path. Under ssrfr's default (`allow_downgrade` false,
ssrfr-v1.md §5.3) those redirects are now refused. SITE-xxfycdgc's NEWS line says that under the default, an https
sitemap that redirects to http is now refused; SITE-oxymkxdw's says that
`safety_level = "crawler"` follows it.

**Amendments.** Once SITE-oxymkxdw lands, ADR-009 §3's safety bullet, ADR-010
§3's downgrade refusal and ADR-011 §1's bullet for sitemapr's own fetches hold
under sitemapr `safety_level = "strict"` only; how a crawler address-class
refusal is reported is open (below). Each carries a dated note pointing here.

**The ssrfr pin.** `allow_downgrade` landed in ssrfr after 1.0.0, so the floor
is `ssrfr (>= 1.0.0.9001)`, and sitemapr's first release waits on ssrfr 1.1.0
(SITE-nqjznbyx, 2026-11-15). Since 2026-11-16 only ssrfr's
`allow_provider_endpoints` reopens a provider endpoint (ssrfr-v1.md §5.0, ssrfr
13008a4), so an allowed range does not. The floor does not guarantee that:
13008a4 did not bump the version, so `1.0.0.9001` also admits 357ea98, which
predates it (SITE-nqjznbyx, 2026-11-17). The guarantee rests on the `Remotes:`
SHA pin (4398c5c or later, which contains 13008a4), and later on ssrfr 1.1.0.

The floor is `ssrfr (>= 1.1.0)` since 2026-12-25 (#73), for
`ssrf_fetch_batch()`. The floor does not guarantee it: ssrfr's development
version was 1.1.0 from 2026-12-05, 19 days before that function, and with such a
version `max_active` above 1 fails. The guarantee is again the pin
until 1.1.0 is on CRAN: 4120398,
ab0df58 since 2026-12-26 (#142), and e79526a since 2026-12-28. The first
also has the bounded gzip decoding of ssrfr#36. The second says when a hop
started (ssrfr#43), without which a throttle keeps no gap, and gives the status
of an answer that it could not decode (ssrfr#40).

Open, for SITE-oxymkxdw:

- Where the two settings live: `request_policy()` fields or entry-point
  arguments.
- Whether `"crawler"` reports an address-class refusal apart from a strict
  refusal, as robotstxtr's `unreachable_local` does. The owner's answer names
  only the downgrade. Sitemap and source fetches (`FETCH_*`) have no
  `evidence_status`. Inspected pages do: `R/page-fetch.R` maps a refusal to
  `safety_refused` (ADR-009), which is where such a split would go.
- Whether `fetch_allow_ranges` reaches robotstxtr. If it does not, a caller who
  lists a staging host gets its sitemaps fetched while its robots rows stay
  refused.

Built by SITE-oxymkxdw (2026-12-15), pending the owner's review of the first
item; the other two stay open:

- Both settings are `request_policy()` fields, `safety_level = "strict"` and
  `fetch_allow_ranges = character()`. Every fetching entry point already
  takes a policy and threads it to `fetch_chain()`, so the two reach sitemap
  documents, index children, `probe_url()`, discovery and page inspection
  through one argument, and `fetch_ssrf_policy()` reads them. Validation
  follows robotstxtr's (`R/fetch-safety.R`), with sitemapr's
  `sitemapr_invalid_safety_level` and `sitemapr_invalid_fetch_allow_ranges`
  classes under `sitemapr_invalid_request_policy`. An entry naming exactly one
  provider endpoint is refused as such, under ssrfr 1.1.0 as before it
  (robotstxtr ROBO-yecdcaqx).
- `FETCH_SSRF_BLOCKED` is `active` and `fatal`, like the other source fetch
  codes: `fetch_failure_code()` returns it for every `sitemapr_ssrf_blocked`,
  a strict downgrade included, for a submitted sitemap and a robots-declared
  one. A refused index child is a rejected tree row with reason `blocked`,
  discovery's word, rather than `unfetchable`.
- The robots facts still get neither setting (§7), so the third item is
  unchanged: a listed range reopens sitemapr's own fetches only.

Closed on 2026-12-25 by seor ADR 0016 (#125). The settings stay on
`request_policy()` (§5 there). `"crawler"` reports an internal address as
refused, as `"strict"` does, with ssrfr's reason code (§4). A listed range and
the level reach robotstxtr (§1).

### 4. `fetch_limits(timeout)` is a whole-chain limit

`timeout` is passed to ssrfr's `total_timeout` and covers the whole redirect
chain, as XHR's `timeout` (WHATWG XHR `send()` steps 11-12) and curl
`--max-time` do. The help page and one NEWS line say so. No RFC or WHATWG rule
sets a timeout; Fetch caps redirects at 20 (owner, 2026-11-15).

ssrfr accepts only a whole number of at least 1 for `total_timeout`, so the
value is mapped as `max(1, ceiling(timeout))`. That is a spec mapping, not an
owner answer (SSRF-riozjtgw, N1). Today `check_limit()` in `R/fetch-config.R`
accepts 0 and fractions.

Closed 2026-12-02 (SITE-xxfycdgc, !130): the connection timeout. ssrfr's `connect_timeout`
defaults to 3 s per connection attempt (ssrfr-v1.md §5.3); sitemapr does not
keep that default. *Changed 2026-12-28 (#162):* an attempt gets half of the
chain's budget, at least 3 s and at most 10 s, but never more than the budget
(`fetch_connect_timeout()`). Before, it got all of it, as under httr2, so the
second address of a host was never tried when the first stayed silent. With 10 s
a lost packet can still be sent three times more, so a slow site is still
reached.

Closed 2026-12-02 (SITE-xxfycdgc, !130): retries under `request_retry()`. A transient
result prepares the hop again, so ssrfr resolves and checks the name afresh,
and a retry never counts as a redirect (`fetch_chain_retry()`). A retry starts
only when at least one second of the chain's `timeout` is left after the
wait. A retried first hop gets a new ssrfr policy holding only what is left of
it. A retried redirect hop cannot: ssrfr fixes `total_timeout` and
`max_redirects` at the first hop and refuses a change (ssrfr-v1.md §2.5,
ratified in SSRF-pipbsrtr), and that budget bounds one pass down the chain
without counting the attempts the caller discarded. So a redirect hop's retries
are bounded by ssrfr's fixed chain budget, with sitemapr's count deciding
only whether a retry starts.

Since 2026-12-25 (#73) that count is the chain's own time: its lookups, its
fetches and the waits before its retries. The waits for `request_throttle()`, and
for other chains in a round, are not in it.

### 5. Fetching several children at once under `max_active`

Since 2026-12-25 (#73) `max_active` above 1 fetches the children of an index
side by side, through ssrfr's `ssrf_fetch_batch()` (ssrfr#5). Until then values
above 1 were accepted and ran one at a time (owner, 2026-11-15).

ssrfr fetches a list of hops that are prepared already, and returns when all are
done. It follows no redirect, retries nothing and paces nothing. So
`fetch_rounds()` (`R/fetch-rounds.R`) advances the children's chains in rounds,
one hop of each chain in a round. Each chain keeps its own record and goes
through the same steps as a chain that is followed alone (`fetch_chain()`), so
every check, limit and header rule is the same code. ADR-008's amendment of
2026-12-25 has the rules of a round.

`max_active` is at most 100, as in `ssrf_fetch_batch()`; a higher value counts
as 100. Each hop in flight needs about four open files. When they run out,
libcurl never tries to connect, and ssrfr reports `pin-mismatch` with
`detail$check` `"absent"`. Such a hop of a batch is prepared and fetched once
more by itself (`lacked_files()`), so that `max_active` doesn't turn a sitemap
that can be fetched into one that can't.

A hostile child can hold R for some seconds with a body that is slow to unpack
(`?ssrfr::ssrf_fetch_batch`), and the time counts against the hops beside it.
The children of one index are fetched together all the same: with `max_active`
at 1 such a child costs the call the same time, and a caller who doesn't trust
the sitemaps of an index to leave each other alone keeps it at 1.

### 6. The no-restore credential rule

sitemapr accepts ssrfr's rule (owner, 2026-11-19). On a redirect hop ssrfr
inherits the request plan from the previous binding (`from`) and does not take
a new one, because "allowing a caller to restate the plan on a redirect hop
would let them re-add the credentials the previous hop had just stripped"
(ssrfr `design/specs/ssrfr-v1.md` §2.3). A cross-origin hop drops
`Authorization`, `Proxy-Authorization`, `Cookie`, the body, and every
caller-supplied header not nominated as carryable (§2.3, INV-8).

So a redirect chain that leaves the first origin and returns does not get its
`Authorization` or `auth` back. A login flow that bounces through another
origin loses its auth. This reverses ADR-003 §2's "A hop back on the first
origin carries them again" (SITE-vquagswr).

Caller-supplied headers also stop crossing origins by default. ADR-003 §2 lets
`X-Api-Key` and the like travel to every hop; ssrfr drops every caller header
and the body cross-origin unless the header is nominated as carryable
(ssrfr-v1.md §2.3), and SITE-nqjznbyx lists "Custom `headers` and `auth` stop
crossing origins on redirect" among the semantics that change.

NEWS states the rule, and auth failures are reported clearly, without claiming
that credential removal caused every one (owner, 2026-11-19).

`tests/testthat/test-redirect-credentials.R` ("a chain that returns to the
first origin carries them again") pinned the restore, and SITE-xxfycdgc rewrote
it to pin the new rule. The cross-chain tests in `test-chain-credentials.R`
stay, since that rule stands (below). The credential tests for `tls` in
`test-redirect-credentials.R` ("credential curl options in tls are dropped on a
cross-origin hop", "cookie and netrc sources in tls are dropped on a
cross-origin hop") go with `tls`. `prepare` hooks, spies among them, appear in
`test-redirect-credentials.R`, `test-chain-credentials.R`,
`test-page-credentials.R`, `test-fetch.R`, `test-robots.R`, `test-seed.R`,
`test-audit-pipeline.R`, `test-sitemap-tree.R`, `test-read-sitemap.R` and
`test-validate-sitemap.R`, and go with `prepare`. sitemapr's `ssrf_guard`
appears in `test-fetch.R`, `test-redirect-credentials.R`,
`test-page-inspect.R`, `test-concurrency-contract.R` and `helper-security.R`.
CI installs the pinned ssrfr revision, and at least one test runs real
redirects and the credential rule through it, not only through a fake ssrfr
(owner, 2026-11-19, from the Codex consult; SITE-xxfycdgc).

Closed 2026-12-02 (SITE-xxfycdgc, !130): the propagation spies. A policy spy over the
fake ssrfr replaces them: `spy_policy()` marks a request policy with one
header, and `local_policy_spy()` records the URL of every hop whose request
plan carries it (`tests/testthat/helper-fake-ssrfr.R`). The real-ssrfr tests
are `tests/testthat/test-ssrfr-loopback.R`; "credentials cross no origin and
are not restored (real ssrfr)" runs the no-restore rule through the pinned
ssrfr. `test-redirect-credentials.R` now pins that rule ("a chain that returns
to the first origin does not get them back").

**What stands.** ssrfr governs one chain. ADR-003 §2's rules across chains
stand: each read, audit, tree or discovery source pins the request policy to
the URL the caller passed (`request_policy_pin()`); the http retry of an
inferred-https URL carries no credentials; and an inspected page is pinned to
the advertising entry URL on its origin. Changing them needs a new owner
decision.

Closed 2026-12-02 (SITE-xxfycdgc, !130):

- An auth failure is reported as any other non-2xx terminal status: a
  `sitemapr_http_error` warning, and the record keeps the status. A 401 or 407
  at the end of a chain that left its first origin while its plan carried
  credentials sets `credentials_dropped = TRUE` and adds one sentence: the
  request policy's credentials were not sent with it, since a chain that leaves
  its first origin drops them for good. The message does not say that this
  caused the failure. A 401 or 407 from a chain that never left its first
  origin says nothing about credentials; one that ends back on the first origin
  after leaving it still sets `credentials_dropped`, since the plan stayed
  stripped (`fetch_http_error_message()`, `fetch_terminal_record()`).
- `carry` is offered as `request_policy(carry =)`: header names from `headers`
  that a cross-origin hop may keep, passed to ssrfr's plan `carry`. It refuses
  `Authorization`, `Cookie` and `Proxy-Authorization`, which never cross an
  origin, `User-Agent`, which goes to ssrfr's policy rather than the plan, and
  a name `headers` does not set (`request_policy_check_carry()`).
- The cross-chain rules above ("What stands") apply to the inferred-https
  retry: when an
  inferred-https bare host fails at the connection level or redirects to
  http, sitemapr starts a new chain at the http form of the URL it was given,
  with the https URL as its origin, so that chain carries no credentials. An
  https URL the caller gave explicitly still refuses the downgrade
  (`fetch_connection_failure()`).

### 7. ADR-011's revisit condition is answered: the robots layer stays strict

ADR-011's first revisit condition is "sitemapr exposes `safety_level` to its
own callers". §3 will do so, for sitemapr's own fetches only. The robots layer
keeps calling `robots_evaluate_url_v1()` without `safety_level`, so its rows
are always `"strict"` and never `unreachable_local`, and the
`ROBOTS_INDETERMINATE` excerpt does not need to say which level produced a row.
The owner decided this on 2026-12-02 ("always strict"), confirming the
2026-11-17 scout recommendation on SITE-nqjznbyx (item (a): "answers ADR-011's
revisit condition: robots layer stays strict"). Aligning these safety settings
across sitemapr, robotstxtr and ssrfr is seor's SEOR-rqwlrldt.

**Reversed on 2026-12-25** (the maintainer, in seor ADR 0016 §1; #125). The
robots check runs under the caller's `safety_level`, `fetch_allow_ranges` and
User-Agent. With a robotstxtr that cannot take them, sitemapr makes no
robots.txt request through it (§2 there). It gets no login and no other header
(§3 there; `R/robots-login.R`).

ADR-011 §1, its Context and its Consequences said sitemapr's own fetches have
no safety level. That changes under §3, and each statement carries a dated
amendment note. ADR-011 §2 is unchanged. Whether `fetch_allow_ranges` reaches
robotstxtr is open (§3).

---

## What ADR-003 keeps

ADR-003 §1-4 are superseded in part since SITE-xxfycdgc landed (2026-12-02,
!130):

- **§1.** The guard is ssrfr's. It resolves exactly once per hop and connects
  only to a validated address (ssrfr-v1.md INV-5), so the deferral of DNS
  resolve-then-check no longer applies. `ssrf_guard = FALSE` is gone (§2).
- **§2.** Per-hop revalidation is ssrfr's. The restore on a return to the
  first origin is reversed, and caller-supplied headers stop crossing origins
  by default (§6). The cross-chain pin, the credential-free http retry and the
  page pinning stand. The `proxy` and `prepare` provisions go with
  those fields, and the credential curl options in `tls` go with `tls`.
- **§3.** The timeout row is §4 of this ADR. The other limits stay. ssrfr
  enforces the network-path ones (`max_redirects`, `max_response_size`), and
  `R/decompress.R` keeps its own ceiling for `.gz` files (SITE-nqjznbyx).
- **§4.** The "SSRF guard" row reads `ssrfr`. The other rows are unaffected.

§5 (default User-Agent) stands. ssrfr owns the transport and takes the string
as `user_agent`.

The page cap: ADR-003 §3 and ADR-010 §2 say the page fetch stops on reaching
`page_body_cap` and keeps the prefix. ssrfr's opt-in `truncate_body` (default
false) keeps a 2xx body's first `max_response_size` bytes (ssrfr-v1.md §5.3,
SSRF-pnzhhlve, ssrfr ff6a6f3, inside the pinned 4398c5c). So the page path can
keep that stop-at-cap behavior with `truncate_body = TRUE` and
`max_response_size = page_body_cap`.

Closed 2026-12-02 (SITE-xxfycdgc, !130): the page path does not use `truncate_body`. It
reads the whole body under the 500 MB per-resource ceiling, then keeps the
first `page_body_cap` bytes and marks the artifact `truncated`
(`page_fetch_terminal()` in `R/fetch.R`), the fit study's read-then-truncate
(SSRF-riozjtgw, N3). The rule is the same for every status: a non-2xx page body
over the cap is cut and marked `truncated` too, and its outcome stays
`http_status`; only a truncated 2xx becomes `partial`
(`page_outcome_for_status()`). A body of any status over the 500 MB ceiling is
discarded and the outcome is `incomplete`.

---

## Consequences

### Positive

- One guard for sitemapr, robotstxtr and ssrfr, with no vendored matcher to
  keep in sync.
- DNS rebinding and hosts that resolve to private addresses are covered,
  which ADR-003 §1 left open.
- A caller reaches one internal range without turning the guard off.

### Negative / accepted trade-offs

- Corporate-proxy-only and broken-certificate sites cannot be fetched.
- Under the default, an https sitemap, index child, probe or discovery fetch
  that redirects to http is refused; before the switch it was followed.
  `"crawler"` will follow it (SITE-oxymkxdw).
- Index expansion is sequential until ssrfr has concurrency (it has since
  2026-12-24; see the amendment of 2026-12-25 to ADR-008).
- A login flow that leaves the first origin and returns loses its auth.
- Caller-supplied headers such as `X-Api-Key` no longer reach another origin
  on a redirect unless nominated as carryable.
- `fetch_limits(timeout)` changes meaning: a chain that fit a per-request
  timeout can now time out, and 0 and fractions round up.
- The first release waits on ssrfr 1.1.0, and sitemapr pins ssrfr from GitLab
  until CRAN serves it.

---

## Alternatives considered

- **Keep an unguarded path for proxies, TLS options and request hooks.**
  Rejected (owner, 2026-11-15): no sitemap standard reviewed needs them, and
  support, if ever needed, goes into ssrfr.
- **Deprecate `ssrf_guard = FALSE` over a release.** Rejected (owner,
  2026-11-15): there are no users.
- **A third, `trusted` safety level.** Rejected by robotstxtr ADR 0001 §6: it
  would reopen every range and the metadata names, where a named range grants
  only what the caller needs.
- **Restore credentials on a return to the first origin.** Rejected (owner,
  2026-11-19), in favor of ssrfr's rule.
- **Wait for concurrency in ssrfr.** Rejected (owner, 2026-11-15): sequential
  fetching is accepted for the first release.

---

## Revisit conditions

- ssrfr gains concurrency (SSRF-vegopzkv). `max_active` above 1 can then mean
  what ADR-008 describes. Done on 2026-12-25 (#73).
- Corporate-proxy-only or broken-certificate sites come to matter. The support
  goes into ssrfr (§2).
- Callers report login flows that the no-restore rule breaks.
- sitemapr passes `safety_level` to robotstxtr. ADR-011's revisit condition then
  applies again.
