# Why a request was refused, as every result says it (seor ADR 0016 §4).
#
# ssrfr gives each refusal a reason code, such as "private" or "downgrade"
# (`ssrfr::ssrf_vocabulary("reason_codes")`). It gets into a result unchanged,
# as `reason_code`: in a finding's evidence, a tree row, a problem and a probe.
# A message also names the host that was refused, which after a redirect is not
# the one the caller typed. For sitemapr's own requests it names the address
# too, which tells the caller what range to list in `fetch_allow_ranges`.
#
# "parse" and "malformed-address" have the code as well, but nothing calls them
# a refusal: the address cannot be read (fetch_policy_refusal()).

# ssrfr's code for the condition that ended a fetch, NA for one without: a
# time-out, a dead connection, or too many redirects.
fetch_reason_code <- function(cnd) {
  if (inherits(cnd, "sitemapr_ssrf_blocked") && rlang::is_string(cnd$reason)) {
    cnd$reason
  } else {
    NA_character_
  }
}

# A code with the host it is about, and the address of that host where the host
# is a name: "private; host intranet.test at 10.20.0.7".
refusal_text <- function(code, host = NA_character_, address = NA_character_) {
  if (!rlang::is_string(host) || is.na(host) || !nzchar(host)) {
    return(code)
  }
  known <- rlang::is_string(address) && !is.na(address)
  if (known && !grepl(address, host, fixed = TRUE)) {
    host <- sprintf("%s at %s", host, address)
  }
  sprintf("%s; host %s", code, host)
}

# The same of a condition.
fetch_refusal_text <- function(cnd) {
  refusal_text(cnd$reason, cnd$host, cnd$address)
}

# The host of `url`, NA for one that cannot be read.
refused_host <- function(url) {
  if (!rlang::is_string(url) || is.na(url)) {
    return(NA_character_)
  }
  host <- parse_url_adapter(url)$host[[1L]]
  if (is.na(host)) NA_character_ else host
}

# `findings` with what to do about each refused request as its hint.
add_refusal_hints <- function(findings) {
  code <- vapply(
    findings$evidence,
    function(x) if (is.null(x$reason_code)) NA_character_ else x$reason_code,
    ""
  )
  at <- which(!is.na(code) & is.na(findings$remediation_hint))
  findings$remediation_hint[at] <- vapply(code[at], refusal_advice, "")
  findings
}

# Note a robots.txt that root discovery was refused, for call_problems(). No row
# of a tree is about it, and it may name sitemaps that nothing else does.
log_refused_robots <- function(policy, url, answer) {
  if (fetch_policy_refusal(answer)) {
    code <- fetch_reason_code(answer)
    problem <- parse_problems(
      "warning",
      "fetch",
      url,
      sprintf(
        paste(
          "The request for %s was refused (%s), so the sitemaps it names are",
          "not known. Hint: %s."
        ),
        url,
        fetch_refusal_text(answer),
        refusal_advice(code)
      ),
      reason_code = code
    )
    note_call_problem(policy, problem)
  }
  invisible(NULL)
}

# The problems of a call that are about none of its sources. They are kept on
# the call's log (R/held-back.R).
call_problems <- function(policy) {
  rbind(policy$held_back$problems, held_back_problems(policy))
}

note_call_problem <- function(policy, problem) {
  log <- policy$held_back
  if (!is.null(log)) {
    log$problems <- rbind(log$problems, problem)
  }
}

# What a caller can do about an address that was refused with `code`.
refusal_advice <- function(code) {
  switch(
    code,
    downgrade = paste(
      "it redirects from https to http:",
      "request_policy(safety_level = \"crawler\") follows that"
    ),
    userinfo = paste(
      "no address with a login in it is fetched: pass a login of your own with",
      "request_policy(auth = )"
    ),
    "cloud-metadata" = paste(
      "this is a cloud provider's metadata address, which is never fetched"
    ),
    scheme = "only http and https addresses are fetched",
    port = "no request can go to this port",
    "numeric-literal" = "write the IP address in its usual form",
    parse = ,
    "malformed-address" = "the address cannot be read; correct it",
    if (code %in% listable_reasons) {
      paste(
        "this is an internal or reserved address: if you expected a request to",
        "go there, list its range in request_policy(fetch_allow_ranges = )"
      )
    } else {
      "this kind of address is never fetched"
    }
  )
}

# The codes of addresses that `fetch_allow_ranges` can open. ssrfr refuses the
# others, such as an IPv6 address that holds an internal IPv4 one, whatever is
# listed.
listable_reasons <- c(
  "loopback",
  "private",
  "link-local",
  "shared",
  "unspecified",
  "this-network",
  "multicast",
  "reserved"
)
