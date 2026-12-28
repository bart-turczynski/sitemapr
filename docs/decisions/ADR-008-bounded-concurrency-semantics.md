# ADR-008: Deterministic bounded-concurrency semantics for child fetches

- Status: Accepted; amended 2026-07-30 (page inspection stays sequential) and
  2026-12-25 (rounds of ssrfr batches, blocks fetched ahead): see the amendments
  at the end
- Date: 2026-07-11
- Deciders: Bart Turczyński
- Related: `docs/decisions/ADR-003-network-safety-policy.md`
  (limits, per-hop guard), `R/index-expansion.R` (traversal loop,
  aggregate budgets), `R/request-policy.R` (`request_throttle()` / throttle state),
  SITE-dkyusnsu (this contract), SITE-tktfxoxe (implementation)

---

## Context

`discover_sitemaps()` and index expansion walk a `sitemapindex` by fetching each
child sitemap, parsing it, and (for nested indexes) recursing. Today every
child fetch is **sequential**: `expand_index_node()` loops over the deduped,
capped child list and calls `expand_index_child()` one child at a time
(`R/index-expansion.R`). For a large index tree this is network-bound and slow,
because each fetch's round-trip latency is paid serially even though the
requests are independent.

Concurrency is the obvious speedup, and `httr2::req_perform_parallel()` gives us
a well-defined primitive to build on: it performs a list of requests with a
`max_active` worker cap, **returns the responses in request order** (not
completion order), and takes an `on_error` argument (`"return"` /`"continue"`)
that decides whether a failed request aborts the pool or is captured in place
and reported alongside the successes.

Introducing concurrency into a library whose contract today is a *deterministic*
row/finding table raises a sharp risk: if any observable output depends on the
order children happen to complete, two runs of the same input could disagree,
and the aggregate budgets (`max_total_sitemaps` / `max_total_urls`) could
truncate at different catalog positions from run to run. That is unacceptable
for a package used to produce reproducible audits.

Several questions therefore needed a settled answer before implementation
(SITE-tktfxoxe) begins:

1. What exactly is allowed to change when concurrency is on, and what must stay
   bit-for-bit identical to sequential mode?
2. How do the two independent rate limits — a global worker cap and the existing
   per-host throttle — compose?
3. How are the aggregate traversal budgets enforced when many fetches are in
   flight at once, so we never over-fetch and always truncate at the same point?
4. How does a single child's failure behave — abort the walk, or degrade to the
   same finding it produces today?
5. How do nested indexes fit into a level-bounded scheduler?
6. Today's per-host throttle state is scoped **per phase**, not per operation.
   Does concurrency inherit that seam, or must it unify it?

This ADR records the **approved** answers. It is a decision record, not an
implementation: no concurrency code lands here.

---

## Decision

### 0. Load-bearing invariant: concurrency is a scheduling optimization only

**The observable output of a traversal is byte-identical between sequential and
concurrent mode.** Concretely, for the same input and the same limits/policy,
the following are identical regardless of the order in which child fetches
complete:

- the URL **rows** and their **order**,
- the **`sources`** fetch-metadata records and their order,
- the **`problems`** / **findings** and their order,
- the **`tree`** rows and their order, and
- the exact **budget-truncation point** — which child is the last accepted and
  which is the first rejected with `reason = "url-budget"` /
  `"index-expansion"`.

Output is always emitted in **source / catalog order** — the deduped, capped
child order that `dedup_and_cap_children()` already fixes — never in child
**completion** order. This mirrors `httr2::req_perform_parallel()`, which
returns responses in request order: concurrency changes *when* a child's bytes
arrive, never *where* its rows land in the result.

Everything below is subordinate to this invariant. Any behavior the scheduler
cannot make byte-identical to sequential mode is out of scope for opt-in
concurrency and must instead be an explicit, separately-flagged behavior
change.

### 1. Opt-in; default sequential; sequential always available

Concurrency is **opt-in**. The default remains **sequential** expansion,
byte-identical to today's `expand_index()` path. A caller enables concurrency
explicitly (e.g. a `max_active`/worker argument or a concurrency object on the
request boundary; the exact surface is fixed by SITE-tktfxoxe). Sequential mode
is not a legacy fallback that may be removed — it is the reference semantics the
concurrent path is validated against, and it is always selectable, including as
`max_active = 1`, which MUST be observably identical to the sequential path.

### 2. Two independent rate limits: worker cap and per-host throttle

Two caps compose, and both are respected simultaneously:

- **Global worker cap.** A single `max_active` bound on the number of child
  fetches in flight across the whole operation, mapping directly onto
  `httr2::req_perform_parallel(max_active =)`. Default **4–6** (small, polite;
  final value fixed by SITE-tktfxoxe). The cap is global to one traversal, not
  per index level.
- **Per-host throttle.** The existing `request_throttle()` pacing
  (`policy$throttle`, keyed by canonical `host:port` buckets via
  `throttle_host_key()`) is **layered on top of** the worker cap. The worker cap
  bounds concurrency; the throttle bounds *rate per host*. A host with a
  configured `min_interval` is paced to that interval even when idle workers are
  available, so the two never fight: the effective behavior is "at most
  `max_active` in flight, and no host fetched faster than its throttle allows."

The per-hop SSRF guard (ADR-003) and sitemapr's re-asserted transport controls
run per child exactly as in sequential mode; concurrency never widens the guard
surface or lets a redirect skip a hop check.

### 3. Budgets reserved before dispatch

The aggregate budgets (`max_total_sitemaps`, `max_total_urls`) are enforced by
**reserving budget before dispatch**, never by discarding already-fetched work
after the fact:

- The scheduler walks children in catalog order and only **dispatches** a child
  for which a sitemap-count slot is still available, so it **never over-fetches**
  past `max_total_sitemaps`.
- The URL-row budget (`max_total_urls`) is only known after a leaf parses. To
  keep truncation deterministic, results are **committed in catalog order**: a
  leaf's rows are admitted only once every earlier child in catalog order has
  been committed, and a leaf that would breach `max_total_urls` is left out
  **whole** (never partially) and recorded as a rejected tree row —
  bit-for-bit the rule `add_leaf_index_child()` already applies sequentially.
- The truncation point therefore lands at **the same catalog position**
  sequential mode would cut, independent of completion order. In-flight fetches
  beyond the truncation point are canceled (see §5) and contribute nothing.

### 4. Partial failure: captured in place, same finding as today

A single child fetch error does **not** abort the traversal. This is the
`httr2::req_perform_parallel(on_error = "continue")` analog: the error is
captured in place, attributed to that child, and the walk continues to the
budget. The captured failure becomes the **same** problem/finding it produces
today — `fetch` / `classification` problems with the same wording and the same
rejected `tree` row (`unfetchable` / `http-error` / `unparseable`), all derived
from the one outcome recorded for that child (`R/index-outcomes.R`) — so a run
with one dead child yields an identical result table whether that child was
fetched sequentially or concurrently.

### 5. Nested indexes and cancellation / error propagation

- **Nested indexes.** Concurrency is bounded **within a level**: the children of
  one index are the dispatchable unit. When a child is itself a `sitemapindex`,
  its own children are **enqueued** for scheduling once that index has been
  fetched and parsed (they cannot be known before). Depth, per-index child cap,
  and cycle detection on the identity key apply exactly as today, evaluated in
  catalog order before dispatch, so the set of visited nodes is unchanged.
- **Cancellation.** Once a budget stop is decided (§3), children in catalog
  order *after* the truncation point are not dispatched, and any already-
  dispatched-but-not-yet-committed fetch beyond that point is canceled; a
  canceled fetch produces no rows, no source record, and no finding. Because
  commit order is catalog order, cancellation can never remove a child that
  sequential mode would have kept.
- **Error propagation.** Per-child *fetch* errors are captured (§4), never
  propagated. Only a **non-per-child** failure — a caller streaming-callback
  error (`sitemapr_stream_callback_error`), a resource-ceiling abort
  (`sitemapr_body_ceiling`), or an internal scheduler fault — aborts the whole
  operation, and it does so **deterministically**: the abort is attributed to
  the earliest child in catalog order that triggers it, so which error surfaces
  does not depend on completion timing.

### 6. Throttle unification: one per-operation host-bucket store (requirement)

Today the per-host throttle state is scoped **per phase**, not per operation.
`expand_index()` builds one `throttle_state` (via `throttle_state_new()`) and
shares it across all children of that single call, including nested indexes —
but `discover_sitemaps()` runs **discovery** (`R/discovery.R`, `R/robots.R`) with its
own throttle state and then calls `expand_index()` **once per accepted
top-level candidate** (`sitemap_tree_expansions()` passes no `throttle_state`,
so each call builds a fresh one). Consequently two same-host indexes discovered
in one `discover_sitemaps()` walk, and the discovery requests that preceded them, do
**not** pace against each other: each phase has its own host buckets.

**The concurrency scheduler MUST own a single per-operation host-bucket store,
shared across discovery and every index expansion of that operation.** This is a
requirement of the SITE-tktfxoxe implementation, not an optional refinement:
without it, "polite, host-throttled" concurrency would still let one operation
hammer a single host across phase boundaries, defeating the throttle. Concretely
the operation builds one `throttle_state` up front and threads it through
discovery, robots, and all `expand_index()` calls (the `throttle_state`
parameter already exists on `fetch_source()`, `expand_index()`, and the
discovery/robots helpers precisely so this store can be threaded in). This
unification is a behavior change relative to today's per-phase pacing, but it
only makes pacing **stricter** (never looser) and does not affect the row/
finding/tree output, so it stays within the §0 invariant.

---

## Consequences

### Positive

- A concrete, testable contract: the concurrent path is validated by asserting
  its output is byte-identical to the sequential reference under every permuted
  completion order (see `tests/testthat/test-concurrency-contract.R`).
- Reproducible audits are preserved: rows, findings, order, and the truncation
  point are completion-order-independent by construction.
- Rate limiting is well-defined: a global worker cap and a per-host throttle
  compose without fighting, and the throttle now binds the whole operation.
- Partial failure and cancellation are deterministic and match today's findings.

### Negative / accepted trade-offs

- Committing results in catalog order means a fast-completing later child may
  wait on a slow earlier child before its rows are admitted; the scheduler holds
  completed-but-not-yet-committed leaves briefly. This bounds throughput below a
  completion-order-emit design, and is the deliberate price of determinism.
- Unifying the throttle store across phases (§6) makes discovery + expansion
  pace against one set of host buckets, so a `discover_sitemaps()` run against a
  single-host site is paced more strictly than today. Accepted: stricter pacing
  is the polite direction and does not change observable output.

### Next step — implementation child

**SITE-tktfxoxe** implements this contract. It must provide a **scheduler
abstraction** that:

- owns the single per-operation host-bucket throttle store (§6) and threads it
  through discovery, robots, and all index expansions;
- drives `httr2::req_perform_parallel()` (or an equivalent bounded worker pool)
  under the global `max_active` cap (§2), layered on the per-host throttle;
- dispatches children in catalog order with budget reservation (§3) and commits
  their results in catalog order, so rows/sources/problems/tree and the
  truncation point are byte-identical to the sequential `expand_index()` path;
- captures per-child fetch failures in place as today's findings (§4) and
  cancels post-truncation in-flight fetches (§5); and
- keeps sequential mode (`max_active = 1` / concurrency off) as the reference
  path it is diffed against.

When SITE-tktfxoxe lands, it deletes the `skip()` guards in
`tests/testthat/test-concurrency-contract.R` and implements against those
assertions.

---

## Amendment (2026-07-30, SITE-rjhmkqnd): page inspection stays sequential

`page_inspection_run()` (`R/page-inspect.R`) is the one remaining sequential
fetch loop after SITE-hxzmvlkn made index-expansion child prefetch genuinely
concurrent. Making it concurrent too is **not** a mechanical repeat of that
change, and this amendment settles that it is not going to be done as one.

### The asymmetry

§3 enforces budgets by **reserving before dispatch**. That works for a
count-based budget: a sitemap-count slot can be claimed before the request goes
out. Page inspection's loop is `check-cap → fetch → tally`, and
`page_inspection_cap_hit()` breaks on four **cumulative** quantities:
`max_pages`, `max_requests`, `max_bytes`, `max_seconds`.

The first two are counts and are reservable exactly as §3 describes. The other
two are not, and cannot be made so: the byte cost of a page is known only once
it has been fetched, and elapsed time is not ownable in advance at all. So
dispatching a batch concurrently changes **which pages are sampled** when a byte
or time cap trips mid-batch.

### Must the sample be deterministic? Yes — and for a stronger reason

Not merely by symmetry with index expansion. The sample **is** the finding set:
`PAGE_*` findings are emitted per sampled URL, so a sample that depends on
completion order makes the findings tibble depend on completion order. That
breaks the reproducible-audit property §0 exists to protect, and it breaks it at
the level of the findings contract rather than of a scheduling detail.

### Both routes to determinism under concurrency fail

**Over-fetch and discard.** Dispatch a wave, tally it, then keep only the prefix
sequential mode would have kept. The output is byte-identical — and the design is
still wrong. The discarded fetches are *real requests against a third-party
site*: `st$requests` counts `length(art$hops)` and those hops happened.
`max_requests` and `max_bytes` are **politeness budgets bounding impact on the
site being inspected**, not bookkeeping about how much data is retained.
Over-fetching preserves the reported number while breaking the thing the number
is for. A slow inspection is a better failure than a rude one.

**Bounded waves, cut on wave boundaries.** No waste, but the truncation point
moves: the sample, and therefore the findings, differ from sequential. §0 already
classifies this — "any behavior the scheduler cannot make byte-identical to
sequential mode is out of scope for opt-in concurrency and must instead be an
explicit, separately-flagged behavior change."

### Decision

Page inspection **remains sequential**. This is an amendment to ADR-008, not a
successor to it: §0's own escape clause already governs the case, so no new
contract is being written — what is being recorded is that the case falls
outside, deliberately.

Nothing regresses. `page_inspection_run()` threads no `max_active` and exposes
no concurrency knob, so unlike index expansion there is no public concurrency
contract left unsatisfied.

### Consequence, accepted

Inspecting N pages costs N round trips. That is a real latency cost on the
default `max_pages = 50` sample, and it is accepted: the alternative trades a
politeness guarantee for latency.

### If it is ever taken up, the shape is already constrained

A future concurrent page-inspection design does not get to re-open the questions
above. It must:

- gate dispatch on the **reservable** count budgets (`max_pages`,
  `max_requests`) exactly as §3 does;
- check `max_bytes` / `max_seconds` at **wave boundaries**, accepting an
  overshoot bounded by `(wave size − 1) × page_body_cap` — statable only because
  `page_fetch_terminal()` truncates every page at `page_body_cap`;
- ship **opt-in and default-off**, as a documented cap-semantics change, since
  its output is by construction not byte-identical to sequential; and
- build on `fetch_rounds()`, whose chains record every hop, and turn each chain
  into the page artifact at the page's turn, truncated at `page_body_cap`.

---

## Amendment (2026-12-25, #73): rounds, and blocks fetched ahead

Fetches go through ssrfr now (ADR-013), not `httr2::req_perform_parallel()`.
What §0 to §6 promise about the output stands, for servers that answer the same
request the same way each time and keep up with the requests. When two children
redirect to one URL that answers differently at each visit, the order of the
requests decides which child gets which answer. This is how the children are
scheduled.

**Rounds.** `ssrf_fetch_batch()` takes prepared hops and returns when all are
done, so the redirect chains of several children advance in rounds
(`fetch_rounds()`). In a round every chain that has a hop due gets it prepared
and fetched, at most `max_active` at a time. A redirect's next hop is due in the
next round, and a retry once its wait is over. A slow hop holds up the end of
its round, not the other hops in it.

- *Throttle (§2).* A throttled round holds one hop for each host whose turn has
  come. A second one would start when ssrfr had a slot for it, at a time that
  the throttle would not know. A host's interval counts from the end of its own
  hop, alone and in a round: the clock right before the call, plus what ssrfr
  says of the hop, `started` and the time it took (#142). The request goes out
  between those two moments, once a connection is open, and nobody knows when.
  So from the start of the hop two requests could follow each other too soon,
  and from its end they can't. The price is that a host gets one request in its
  interval plus the time it takes to answer. A slow host in a round delays
  another one's next hop, a retry included, to the end of the round, and no
  further. With one host, rounds take a little longer than turns, as a hop is
  prepared after the wait and not during it.
- *Time.* A chain's `timeout` counts the chain's own time, not the rounds it
  sat through (ADR-013 §4).

**Blocks (§3).** The children are not all fetched before the first is dealt
with, but in blocks of four times `max_active`. The loop asks for the next block
when it comes to the first child that is not covered. So a call that stops at a
limit has asked for at most one block in vain for each index that it was in,
and as many bodies at most wait in memory: an answer goes when its child is
read, or turns out to be a sitemap that was read already.

**The number of requests** is the same at every `max_active`, except that some
answers fetched ahead are not used (§5). §3's "never over-fetches" holds for
what is known when a block is fetched:

- the children after the limit on URLs, in the block at hand. The limit on
  sitemaps is never passed: a nested index waits until its siblings were read
  (see the amendment on #150), so nothing takes a slot that was reserved;
- a child that an earlier sibling redirects to;
- the target of a redirect that an earlier sibling turns out to be. One at a
  time, a redirect to a sitemap that was read is not followed. A chain that
  followed it ahead of its turn is cut off there when its turn comes, with the
  headers that its later hops carried (#150).

**What counts (§3).** `max_total_sitemaps` counts each child that is asked for,
whether it answers or not (#151). From a site root it counts those that
robots.txt names too, in the same walk (`R/site-register.R`).

**Errors and notes (§5).** A child's warning, record, note about held-back
headers and internal error come at its turn, from its finished chain. A child
that is never reached leaves none.

## Amendment (2026-12-28, #150): one queue, level by level

One call reads each sitemap once, whatever leads to it, and its limits hold for
all of it. A walk that goes into each nested index at once, as before, meets a
sitemap by whatever way comes first. A long way then hides what a shorter one
would have shown, or needs a second visit. So the indexes of a call wait in one
queue, first in, first out (`explore_indexes()`): those that a site declares,
then those that they list, and so on.

- **The first way is a shortest one.** The depth in the queue never decreases.
  What is too deep when it is met stays too deep, and no index is looked through
  twice.
- **Order.** The rows of an index's own sitemaps come before those of the nested
  indexes. The result has a part for each index that was submitted or declared,
  with what was first met below it.
- **Loops** are named in the end, from all links between the indexes: a link
  that is part of a loop and leads back to an index that was read earlier, or to
  itself. Every loop has one, whatever is declared first.
- **A limit on entries.** An entry that is known costs no request, so the limit
  on sitemaps does not bound it. An index that would bring the entries of all
  indexes above the highest of ten times `max_total_sitemaps`, `max_children`
  and 500,000 is not followed, and says so with `INDEX_TOTAL_SITEMAPS_EXCEEDED`.
  `Inf` lifts this too.
- **What a limit left out** is counted for each index that was submitted or
  declared, as what that index leads to. Two of them can count the same sitemap.

**A second request** for one address is still made in two cases. One is where the
first one says nothing about it: after a chain of redirects that ended by the
time limit or the redirect limit on the way. The other is a policy with headers
or a login that only the caller's own site gets (ADR-013 §6). A site can answer
a request with them and one without them in different ways, and what an index
lists is asked for on behalf of the site that led to that index. So with such a
policy a sitemap is known by three things: its address, the site whose headers
were at stake, and whether they went along. A sitemap that a site and another
site lead to is read with the headers and without them. A file names several
sites, each with the caller's headers (ADR-003 §2), and a sitemap that two of
them lead to is read once for each, even where nothing went along.
