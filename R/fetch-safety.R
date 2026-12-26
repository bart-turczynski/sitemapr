# The two safety settings of a request policy (ADR-013 §3, after robotstxtr
# ADR 0001 §1 and §6): `safety_level` and `fetch_allow_ranges`. Both ride on
# `request_policy()`, so every fetch a call makes reads them from the policy it
# already carries, and `fetch_ssrf_policy()` turns them into ssrfr's
# `allow_downgrade` and `allow_ranges`. The robots check passes both to
# robotstxtr (robots_fetch_settings(); seor ADR 0016 §1).
#
# The validators follow robotstxtr's (`R/fetch-policy.R` there), so the names,
# the checks and the wording match; the condition classes are sitemapr's.

# The `safety_level` value set. "strict", the default, refuses an https to http
# redirect; "crawler" follows it as an ordinary hop.
fetch_safety_levels <- function() {
  c("strict", "crawler")
}

# The safety level a request policy fetches under. A policy built before the
# field existed fetches under "strict".
policy_safety_level <- function(policy) {
  level <- policy$safety_level
  if (is.null(level)) "strict" else level
}

# The CIDR ranges a request policy reopens; none by default.
policy_allow_ranges <- function(policy) {
  ranges <- policy$fetch_allow_ranges
  if (is.null(ranges)) character() else ranges
}

safety_reject <- function(message, class, lines = FALSE) {
  class <- c(class, "sitemapr_invalid_request_policy")
  abort(message, lines = lines, class = class)
}

# `safety_level` must be one value of fetch_safety_levels().
request_policy_check_safety_level <- function(safety_level) {
  levels <- fetch_safety_levels()
  ok <- is.character(safety_level) &&
    length(safety_level) == 1L &&
    !is.na(safety_level) &&
    safety_level %in% levels
  if (!ok) {
    safety_reject(
      sprintf(
        "`safety_level` must be one of %s.",
        paste0("\"", levels, "\"", collapse = ", ")
      ),
      "sitemapr_invalid_safety_level"
    )
  }
  unname(safety_level)
}

# `fetch_allow_ranges` must be a character vector of CIDR ranges,
# `character()` by default: no NA, no empty string, each entry one that ssrfr
# accepts as an `allow_ranges` entry. It is checked when the policy is built,
# so a bad entry is the caller's error rather than a refused fetch later.
#
# An entry under which ssrfr would admit one of its provider endpoints is
# refused too: those endpoints stay refused whatever the caller lists
# (robotstxtr ADR 0001 §6). ssrfr 1.1.0 refuses an exact endpoint entry while
# constructing the policy, and older versions admit it, so an exact host route
# is checked first, through `deny_ranges`, which both accept; that keeps the
# endpoint refusal apart from "not a range" (robotstxtr ROBO-yecdcaqx).
#
# Returns the ranges as a plain character vector, as passed (no names or
# dimensions, no sorting, no deduplication).
request_policy_check_fetch_allow_ranges <- function(fetch_allow_ranges) {
  invalid <- function(detail) {
    safety_reject(
      paste(
        "`fetch_allow_ranges` must be a character vector of CIDR ranges, such",
        "as \"10.0.0.0/8\", \"fd00::/8\", or \"10.20.0.7/32\" for one address,",
        "with no host bits set.",
        detail
      ),
      "sitemapr_invalid_fetch_allow_ranges"
    )
  }
  if (is.null(fetch_allow_ranges)) {
    return(character())
  }
  if (!is.character(fetch_allow_ranges)) {
    invalid("It is not a character vector.")
  }
  ranges <- as.character(unname(fetch_allow_ranges))
  for (i in seq_along(ranges)) {
    fetch_check_allow_range(ranges[[i]], i, invalid)
  }
  # The entries are also checked together, as the fetch uses them: the check
  # must not rest on endpoint admission being the union of each entry's.
  if (length(ranges) > 1L) {
    together <- fetch_endpoint_check(ssrfr::ssrf_policy(allow_ranges = ranges))
    if (fetch_range_admits_provider_endpoint(together)) {
      fetch_endpoint_reject(paste(
        "`fetch_allow_ranges` together would reopen a cloud provider metadata",
        "endpoint, which stays refused (ADR-013 \u{00a7}3)."
      ))
    }
  }
  ranges
}

# Range sets that already passed the check, by their entries, so the check
# `fetch_ssrf_policy()` repeats on every chain probes ssrfr once per set.
fetch_allow_ranges_checked <- new.env(parent = emptyenv())

# `ranges` checked as request_policy() checks them, from the cache when the
# same set passed before. Returns the checked ranges.
fetch_checked_allow_ranges <- function(ranges) {
  unkeyable <- !is.character(ranges) ||
    length(ranges) == 0L ||
    anyNA(ranges) ||
    !all(nzchar(ranges))
  if (unkeyable) {
    return(request_policy_check_fetch_allow_ranges(ranges))
  }
  key <- rlang::hash(ranges)
  hit <- fetch_allow_ranges_checked[[key]]
  if (!is.null(hit)) {
    return(hit)
  }
  checked <- request_policy_check_fetch_allow_ranges(ranges)
  assign(key, checked, envir = fetch_allow_ranges_checked)
  checked
}

# One entry of `fetch_allow_ranges`, the `i`th.
fetch_check_allow_range <- function(entry, i, invalid) {
  if (is.na(entry) || !nzchar(entry)) {
    invalid(sprintf("Entry %d is missing or empty.", i))
  }
  # A CIDR range is printable ASCII; checked by bytes, so an entry in another
  # encoding or with invalid UTF-8 never reaches ssrfr.
  if (!grepl("^[!-~]+$", entry, useBytes = TRUE)) {
    invalid(sprintf("Entry %d is not a range.", i))
  }
  denied <- tryCatch(
    ssrfr::ssrf_policy(deny_ranges = entry),
    ssrfr_error_invalid_policy = function(e) {
      invalid(sprintf("Entry %d is not a range.", i))
    }
  )
  host_route <- if (grepl(":", entry, fixed = TRUE)) "/0*128$" else "/0*32$"
  if (grepl(host_route, entry) && fetch_range_names_provider_endpoint(denied)) {
    fetch_endpoint_reject(sprintf(
      paste(
        "`fetch_allow_ranges` entry \"%s\" would reopen a cloud provider",
        "metadata endpoint, which stays refused (ADR-013 \u{00a7}3)."
      ),
      entry
    ))
  }
  allowed <- fetch_endpoint_check(ssrfr::ssrf_policy(allow_ranges = entry))
  if (fetch_range_admits_provider_endpoint(allowed)) {
    invalid(sprintf("Entry %d unexpectedly admits a provider endpoint.", i))
  }
  invisible(entry)
}

fetch_endpoint_reject <- function(message) {
  safety_reject(message, "sitemapr_invalid_fetch_allow_ranges", lines = TRUE)
}

# A validated host route names a provider endpoint exactly when denying it
# makes ssrfr report range-denied for an address in its own vocabulary. This
# uses ssrfr's address comparison (equivalent IPv6 spellings included) without
# asking an allow policy to reopen the endpoint.
fetch_range_names_provider_endpoint <- function(policy) {
  for (address in fetch_provider_endpoint_addresses()) {
    code <- fetch_endpoint_code(address, policy)
    if (identical(code, "range-denied")) {
      return(TRUE)
    }
    if (!identical(code, "cloud-metadata")) {
      fetch_endpoint_reject(
        "Cannot check an exact range against ssrfr's provider endpoints."
      )
    }
  }
  FALSE
}

# TRUE when `policy`, built from `fetch_allow_ranges` entries, admits any
# address of ssrfr's provider-endpoint vocabulary, all of which its default
# policy refuses as `cloud-metadata`. A probe ssrfr refuses for any other
# reason proves nothing about the endpoint, so it is an error, not a pass.
fetch_range_admits_provider_endpoint <- function(policy) {
  for (address in fetch_provider_endpoint_addresses()) {
    code <- fetch_endpoint_code(address, policy)
    if (is.na(code)) {
      return(TRUE)
    }
    if (!identical(code, "cloud-metadata")) {
      fetch_endpoint_reject(sprintf(
        paste(
          "Cannot check `fetch_allow_ranges`: ssrfr refused its provider",
          "endpoint %s as \"%s\", not as cloud-metadata, so no range is",
          "accepted."
        ),
        address,
        code
      ))
    }
  }
  FALSE
}

# ssrfr's reason code for a URL on `address` under `policy`; NA when allowed.
fetch_endpoint_code <- function(address, policy) {
  ipv6 <- grepl(":", address, fixed = TRUE)
  url <- sprintf(if (ipv6) "http://[%s]/" else "http://%s/", address)
  fetch_endpoint_check(ssrfr::ssrf_inspect_url(url, policy)$code)
}

# The addresses of ssrfr's provider-endpoint vocabulary. An empty or missing
# vocabulary is an error, so the endpoint check fails closed rather than
# passing every entry.
fetch_provider_endpoint_addresses <- function() {
  addresses <- fetch_endpoint_check(
    ssrfr::ssrf_vocabulary("provider_endpoints")$address
  )
  if (!is.character(addresses) || length(addresses) == 0L || anyNA(addresses)) {
    fetch_endpoint_reject(paste(
      "Cannot check `fetch_allow_ranges`: ssrfr's provider-endpoint",
      "vocabulary is empty or unreadable, so no range is accepted."
    ))
  }
  addresses
}

# Runs one step of the endpoint check, turning any error it raises (ssrfr's
# included) into the classed refusal: the check fails closed, never open.
fetch_endpoint_check <- function(expr) {
  catch_error(expr, function(e) {
    if (inherits(e, "sitemapr_invalid_fetch_allow_ranges")) {
      stop(e)
    }
    fetch_endpoint_reject(paste(
      "Cannot check `fetch_allow_ranges` against ssrfr's provider",
      "endpoints, so no range is accepted:",
      conditionMessage(e)
    ))
  })
}
