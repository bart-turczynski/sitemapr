# ADR-013: One fetch path through ssrfr, and the no-restore credential rule

- Status: Accepted (2026-11-19)
- Date: 2026-12-02
- Deciders: Bart Turczyński. The owner's answers of 2026-11-15 cover §1-5,
  except the timeout rounding in §4, which comes from the fit study. On
  2026-11-19 the owner accepted §6 and §1's one-merge rule, and approved the
  2026-11-17 recommendation that §7 records, walked through with Claude, with
  Codex consulted independently and agreeing.
- Supersedes (in part): ADR-003 §1-4 (see "What ADR-003 keeps")
- Amends: ADR-009 §3, ADR-010 §3 and ADR-011 §1 (the downgrade refusal holds
  under sitemapr `safety_level = "strict"` only; §3)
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
first origin, while sitemapr does today (SITE-vquagswr). The owner accepted
ssrfr's rule on 2026-11-19 (§6).

This ADR records decisions. None of it is built yet: SITE-xxfycdgc and
SITE-oxymkxdw implement it, and until they land ADR-003 describes the shipped
code.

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
over-budget redirect as `sitemapr_redirect_limit`, and the `timeout` cause as
`sitemapr_timeout` (SITE-nqjznbyx, Mapping). The other transport causes give
`FETCH_FAILED`. Which condition class they raise (today `sitemapr_timeout`, or a
new `sitemapr_transport_error`) is open, for SITE-xxfycdgc.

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

**The strict default refuses downgrades sitemapr follows today.** Today only
the page path refuses an https to http redirect (`page_hop_is_downgrade()` in
`R/fetch.R`). `fetch_follow()`, which fetches sitemap documents, index
children, `probe_url()`, discovery candidates and the discovery robots.txt,
follows it. Under ssrfr's default (`allow_downgrade` false, ssrfr-v1.md §5.3)
those redirects are refused. NEWS says so: under the default, an https sitemap
that redirects to http is now refused, and `safety_level = "crawler"` follows
it.

**Amendments.** ADR-009 §3's safety bullet, ADR-010 §3's downgrade refusal and
ADR-011 §1's bullet for sitemapr's own fetches hold under sitemapr
`safety_level = "strict"` only. Under `"crawler"`, a downgrade is followed.
Each carries a dated note pointing here.

**The ssrfr pin.** `allow_downgrade` landed in ssrfr after 1.0.0, so the floor
is `ssrfr (>= 1.0.0.9001)`, and sitemapr's first release waits on ssrfr 1.1.0
(SITE-nqjznbyx, 2026-11-15). Since 2026-11-16 only ssrfr's
`allow_provider_endpoints` reopens a provider endpoint (ssrfr-v1.md §5.0, ssrfr
13008a4), so an allowed range does not. The floor does not guarantee that:
13008a4 did not bump the version, so `1.0.0.9001` also admits 357ea98, which
predates it (SITE-nqjznbyx, 2026-11-17). The guarantee rests on the `Remotes:`
SHA pin (4398c5c or later, which contains 13008a4), and later on ssrfr 1.1.0.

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

### 4. `fetch_limits(timeout)` is a whole-chain limit

`timeout` is passed to ssrfr's `total_timeout` and covers the whole redirect
chain, as XHR's `timeout` (WHATWG XHR `send()` steps 11-12) and curl
`--max-time` do. The help page and one NEWS line say so. No RFC or WHATWG rule
sets a timeout; Fetch caps redirects at 20 (owner, 2026-11-15).

ssrfr accepts only a whole number of at least 1 for `total_timeout`, so the
value is mapped as `max(1, ceiling(timeout))`. That is a spec mapping, not an
owner answer (SSRF-riozjtgw, N1). Today `check_limit()` in `R/fetch-config.R`
accepts 0 and fractions.

### 5. Sequential fetching under `max_active` for the first release

`max_active` stays in the API. Values above 1 are accepted and run one at a
time, and its help page says so in one line (owner, 2026-11-15). The output
stays byte-identical by ADR-008 §0, so only speed changes. Concurrency in ssrfr
is SSRF-vegopzkv, parked, and not a blocker. This ADR does not amend ADR-008.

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
origin carries them again" (SITE-vquagswr), and nothing else in ADR-003 §2.
NEWS states the rule, and auth failures are reported clearly, without claiming
that credential removal caused every one (owner, 2026-11-19).

`tests/testthat/test-redirect-credentials.R` ("a chain that returns to the
first origin carries them again") pins the restore, and SITE-xxfycdgc rewrites
it to pin the new rule. The cross-chain tests in `test-chain-credentials.R`
stay, since that rule stands (below). The tests of the `prepare` hook in
`test-redirect-credentials.R`, `test-chain-credentials.R` and
`test-page-credentials.R` go with `prepare`. CI installs the pinned ssrfr
revision, and at least one test runs real redirects and the credential rule
through it, not only through a fake ssrfr (owner, 2026-11-19, from the Codex
consult; SITE-xxfycdgc).

**What stands.** ssrfr governs one chain. ADR-003 §2's rules across chains
stand until SITE-xxfycdgc decides otherwise: each read, audit, tree or discovery
source pins the request policy to the URL the caller passed
(`request_policy_pin()`); the http retry of an inferred-https URL carries no
credentials; and an inspected page is pinned to the advertising entry URL on
its origin. Keeping them needs no new decision.

Open, for SITE-xxfycdgc:

- How an auth failure is reported: which condition or finding, and what it
  says.
- Custom headers. ADR-003 §2 lets `X-Api-Key` and the like travel to every hop;
  ssrfr drops every caller header cross-origin unless it is nominated. The
  shared spec proposes offering `carry` for non-secret headers (SITE-nqjznbyx);
  that is not decided.

### 7. ADR-011's revisit condition is answered: the robots layer stays strict

ADR-011's first revisit condition is "sitemapr exposes `safety_level` to its
own callers". §3 will do so, for sitemapr's own fetches only. The robots layer
keeps calling `robots_evaluate_url_v1()` without `safety_level`, so its rows
are always `"strict"` and never `unreachable_local`, and the
`ROBOTS_INDETERMINATE` excerpt does not need to say which level produced a row.
The 2026-11-17 scout on SITE-nqjznbyx recommended this, and the owner approved
it with the decomposition (owner, 2026-11-19: "approve as recommended
2026-11-17").

ADR-011 §1, its Context and its Consequences said sitemapr's own fetches have
no safety level. That changes under §3, and each statement carries a dated
amendment note. ADR-011 §2 is unchanged. Whether `fetch_allow_ranges` reaches
robotstxtr is open (§3).

---

## What ADR-003 keeps

ADR-003 §1-4 are superseded in part, once SITE-xxfycdgc lands:

- **§1.** The guard is ssrfr's. It resolves exactly once per hop and connects
  only to a validated address (ssrfr-v1.md INV-5), so the deferral of DNS
  resolve-then-check no longer applies. `ssrf_guard = FALSE` is gone (§2).
- **§2.** Per-hop revalidation is ssrfr's. Only the restore on a return to the
  first origin is reversed (§6). The cross-chain pin, the credential-free http
  retry and the page pinning stand. The `proxy` and `prepare` provisions go with
  those fields, and the credential curl options in `tls` go with `tls`.
- **§3.** The timeout row is §4 of this ADR. The other limits stay. ssrfr
  enforces the network-path ones (`max_redirects`, `max_response_size`), and
  `R/decompress.R` keeps its own ceiling for `.gz` files (SITE-nqjznbyx).
- **§4.** The "SSRF guard" row reads `ssrfr`. The other rows are unaffected.

§5 (default User-Agent) stands. ssrfr owns the transport and takes the string
as `user_agent`.

Open, for SITE-xxfycdgc: the page cap. ADR-003 §3 and ADR-010 §2 say the page
fetch stops on reaching `page_body_cap` and keeps the prefix. ssrfr returns no
partial body, so the mapping reads the whole body under the 500 MB ceiling and
truncates it to `page_body_cap` afterwards (SSRF-riozjtgw, N3). The owner has
not decided that change.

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
  that redirects to http is refused; today it is followed. `"crawler"` follows
  it.
- Index expansion is sequential until ssrfr has concurrency.
- A login flow that leaves the first origin and returns loses its auth.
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
  what ADR-008 describes.
- Corporate-proxy-only or broken-certificate sites come to matter. The support
  goes into ssrfr (§2).
- Callers report login flows that the no-restore rule breaks.
- sitemapr passes `safety_level` to robotstxtr. ADR-011's revisit condition then
  applies again.
