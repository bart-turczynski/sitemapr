# Several redirect chains side by side: the children of an index under
# `max_active` (ADR-008 §2, ADR-013 §5).
#
# ssrfr fetches a list of prepared hops at once and returns when all are done
# (ssrf_fetch_batch()). So the chains advance in rounds: prepare the next hop of
# every chain that has one due, fetch them, and settle each. A redirect or a
# retry is due in a later round. The steps are those of fetch_chain(), so a
# chain ends in a round as it ends alone (R/fetch.R).

# The most fetches at once, as ssrf_fetch_batch() has it.
max_active_limit <- 100L

# Follow the chain from each of `urls`, at most `max_active` hops at a time.
# Returns the finished chains in the order of `urls`; fetch_child_source() takes
# one when it is the child's turn, so that a child fetched for nothing leaves no
# warning, no record and no note (ADR-008 §5).
fetch_rounds <- function(
  urls,
  limits,
  user_agent,
  policy = request_policy(),
  throttle_state = NULL,
  max_active = 1L
) {
  chains <- lapply(urls, function(url) {
    unless_broken(
      list(url = url, policy = policy),
      fetch_chain_start(url, limits, user_agent, policy)
    )
  })
  chains <- lapply(chains, chain_with_host, throttle_state)
  ready <- numeric(length(chains))
  # The clock of the throttle, which a test can replace, or one for this call.
  clock <- throttle_state
  if (is.null(clock)) {
    clock <- clock_new(sleep = retry_sleep)
  }
  while (length(open <- which(!chains_done(chains))) > 0L) {
    hosts <- vapply(chains[open], `[[`, character(1L), "host")
    now <- clock_now(clock)
    turn <- round_turn(hosts, ready[open], now, throttle_state)
    if (turn$at > now) {
      clock_sleep(clock, turn$at - now)
    }
    go <- open[turn$go]
    if (!is.null(throttle_state)) {
      go <- utils::head(go, max_active)
    }
    chains[go] <- fetch_round(chains[go], clock, throttle_state, max_active)
    ready[go] <- vapply(chains[go], chain_due, numeric(1L), clock_now(clock))
    chains[go] <- lapply(chains[go], chain_with_host, throttle_state)
  }
  chains
}

# When the next hop of `chain` is due: its wait for a retry runs from the end of
# its last hop, not from that of the round, or from `now` if that hop never got
# to start.
chain_due <- function(chain, now) {
  if (is.null(chain$ended)) now + chain$wait else chain$ended + chain$wait
}

chains_done <- function(chains) {
  !vapply(chains, function(chain) is.null(chain$done), logical(1L))
}

# `chain` with its `host`: the one that the throttle counts its next hop for, or
# "" where it counts none.
chain_with_host <- function(chain, throttle_state) {
  chain$host <- ""
  if (is.null(throttle_state) || !is.null(chain$done)) {
    return(chain)
  }
  unless_broken(chain, {
    chain$host <- throttle_host_key(chain$current)
    chain
  })
}

# When the next round can start, `at`, and which chains are in it, `go`: those
# whose hop is due by then. Under a throttle that is one for each host whose
# turn has come. A second one would wait in ssrfr for the first, and start at a
# time that the throttle does not know.
round_turn <- function(hosts, ready, now, throttle_state) {
  if (is.null(throttle_state)) {
    at <- max(now, min(ready))
    return(list(at = at, go = which(ready <= at)))
  }
  allowed <- vapply(
    hosts,
    function(host) max(0, throttle_state$next_allowed[[host]]),
    numeric(1L)
  )
  ready <- pmax(ready, allowed)
  at <- max(now, min(ready))
  go <- which(ready <= at)
  list(at = at, go = go[!duplicated(hosts[go])])
}

# One hop of each of `chains`. The hops are prepared first, one after the other,
# as each name has to be looked up.
fetch_round <- function(chains, clock, throttle_state, max_active) {
  prepare <- function(chain) {
    chain <- fetch_chain_prepare(chain)
    chain$ended <- clock_now(clock)
    chain
  }
  chains <- lapply(chains, function(chain) {
    unless_broken(chain, prepare(chain))
  })
  open <- which(!chains_done(chains))
  hops <- lapply(chains[open], `[[`, "prepared")
  several <- sum(vapply(hops, inherits, logical(1L), "ssrfr_binding")) > 1L
  start <- clock_now(clock)
  # An error here is about no one hop.
  results <- with_phase("fetch", NA_character_, fetch_hops(hops, max_active))
  chains[open] <- Map(
    function(chain, result) {
      unless_broken(chain, {
        if (several && lacked_files(result)) {
          chain <- prepare(chain)
          start <- chain$ended
          result <- fetch_chain_hop(chain)
        }
        # A hop that could not be prepared ended there.
        if (inherits(chain$prepared, "ssrfr_binding")) {
          chain$ended <- hop_ended(chain$prepared, start)
        }
        chain_reserve(chain, start, throttle_state)
        fetch_chain_settle(chain, result)
      })
    },
    chains[open],
    results
  )
  chains
}

# When a hop ended, in a fetch that was called at `start`: by then its request
# was out. ssrfr says when the hop started, but its connection opened later, by
# a time that nobody knows. NULL for a hop that never started.
hop_ended <- function(hop, start) {
  if (!is.null(hop$state$started)) {
    start + hop$state$started + fetch_hop_took(hop)
  }
}

# Take the slot of the host that a hop of `chain` was asked of, from the hop's
# own end: from its start, the next request could come too soon. A hop that
# never started takes none.
chain_reserve <- function(chain, start, throttle_state) {
  ended <- hop_ended(chain$prepared, start)
  if (!is.null(throttle_state) && !is.null(ended)) {
    throttle_reserve(throttle_state, chain$host, ended)
  }
}

# Whether libcurl never tried to connect. That is how a hop fails in a batch
# when the process runs out of open files, about four for each hop at once
# (?ssrfr::ssrf_fetch_batch). Alone it may well get them, as with `max_active`
# at 1, so it is prepared and fetched again by itself, in a time of its own.
# Nothing was sent, unless the callback that reads libcurl's trace failed: that
# failure stands, as it does for a hop that is fetched alone.
lacked_files <- function(result) {
  inherits(result, "ssrfr_failure") &&
    identical(result$cause, "pin-mismatch") &&
    identical(result$detail$check, "absent") &&
    length(result$detail$callback) == 0L
}

# The value of `expr`, a step of `chain`. An error that no step expects ends
# this chain alone: a child is fetched ahead of its turn, and may never be
# reached (ADR-008 §5). The caller's time limit is not about the chain, so it is
# passed on.
unless_broken <- function(chain, expr) {
  catch_error(expr, function(cnd) fetch_chain_end(chain, cnd))
}
