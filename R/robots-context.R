# The robots policy/matcher axis carrier and its engine presets (ADR-009 §1,
# docs/sitemap-spec.md §13.0; E.1b, SITE-kwkggijf; promoted to public surface by
# SITE-fsawklnl).
#
# Kept separate from `ruleset_context()` on purpose. ADR-009 keeps its axes
# independent: `ruleset_context()` carries the four sitemap-SOURCE axes, and
# "which engine's robots semantics govern access" is a different question from
# "which engine's sitemap rules am I validating under". One default joins them:
# where the caller names no crawler, an engine's rules ask for its own
# (robots_context_for(), #137).
#
# Axis values are validated against the value sets the INSTALLED `robotstxtr`
# publishes on its own contract, and a bounded backend's token against the
# profiles it accepts, so an axis this build cannot honor fails here rather
# than deep inside the engine. Reading the sibling's published sets also
# means the accepted values follow it rather than a stale copy pinned here.

robots_context_reject <- function(message) {
  abort(message, class = "sitemapr_invalid_robots_context")
}

# A single non-NA, non-empty string, or reject naming the argument.
check_robots_axis <- function(value, arg) {
  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(value)
  ) {
    robots_context_reject(
      sprintf("`%s` must be a single non-empty string.", arg)
    )
  }
  value
}

# A product token is `"*"` (the catch-all group) or an RFC 9309 §2.2.1
# identifier: one or more ASCII letters, `_` or `-`. robotstxtr's v1 facades
# refuse any other value on the google and rfc9309 backends (robotstxtr
# ad577b8) and report each row `input_invalid`, so a token such as
# `"Googlebot/2.1"` or a full HTTP User-Agent fails here. The message names
# both spellings, since `robots_user_agent` reaches this as `product_token`.
check_robots_product_token <- function(value) {
  if (
    !identical(value, "*") && !grepl("^[A-Za-z_-]+$", value, useBytes = TRUE)
  ) {
    robots_context_reject(paste(
      "The robots product token (`product_token`, or `robots_user_agent`)",
      "must be \"*\" or an RFC 9309 identifier: ASCII letters, `_` and `-`",
      "only, such as \"Googlebot\". It is the robots.txt group to match, not",
      "an HTTP User-Agent string."
    ))
  }
  value
}

# The token sitemapr passes to robotstxtr's v1 facades for `product_token`.
# Those facades take only an RFC 9309 identifier, not `"*"` (robotstxtr
# ad577b8). sitemapr's `"*"` means the catch-all group: what a crawler that no
# group names reads. So it is passed as a valid identifier meant for no real
# group, which the google and rfc9309 matchers read as `User-agent: *` (a
# file's value is cut to its token and compared whole, ignoring case). The
# identifier is reserved: a file naming it (say `User-agent:
# sitemapr-catch-all`) would decide the `"*"` context, and the help page says
# so. No identifier avoids that; only an explicit catch-all mode in robotstxtr
# would. The bing and yandex backends refuse `"*"` at construction
# already (check_robots_matcher_profile()), so they never reach this.
robots_catch_all_token <- "sitemapr-catch-all"

robots_engine_product_token <- function(product_token) {
  product_token[which(product_token == "*")] <- robots_catch_all_token
  product_token
}

# Reject an axis value the INSTALLED robotstxtr does not publish. Read from the
# public contract, so the accepted sets follow the sibling rather than a stale
# copy pinned here.
check_robots_axis_value <- function(value, arg, allowed) {
  if (!value %in% allowed) {
    robots_context_reject(
      sprintf("`%s` must be one of %s.", arg, toString(allowed))
    )
  }
  value
}

# Ask the INSTALLED robotstxtr whether `matcher_backend` accepts
# `product_token` (SITE-bthekpqx). Under the `bounded_profiles` token policy a
# backend refuses any token outside its own vendor profiles; robotstxtr main
# (`recorded_profiles`) accepts any well-formed token and refuses only what is
# not one, such as `"*"`. At evaluation a refusal is quiet: every row comes back
# undecided and reads as `ROBOTS_INDETERMINATE`.
# That is how the `yandex` preset shipped "YandexBot" unnoticed (SITE-fsawklnl).
# robotstxtr 0.3.0 publishes the check itself, so the mistake now fails here,
# with the sibling's own classed error
# (`robotstxtr_unresolvable_matcher_profile`); under `bounded_profiles` it
# names the accepted selectors. For an unbounded backend the resolver has no
# closed set and accepts.
#
# An installed robotstxtr older than the resolver is incompatible rather than
# merely old, so it aborts the way robotstxtr_engine_contract() does.
check_robots_matcher_profile <- function(product_token, matcher_backend) {
  ns <- robotstxtr_namespace()
  if (
    !exists("robots_resolve_matcher_profile_v1", envir = ns, inherits = FALSE)
  ) {
    abort(
      sprintf(
        paste0(
          "the installed 'robotstxtr' does not expose ",
          "robots_resolve_matcher_profile_v1(); sitemapr requires %s. ",
          "Update it with %s."
        ),
        robotstxtr_needed,
        robotstxtr_install_hint()
      ),
      class = "sitemapr_robotstxtr_contract"
    )
  }
  robotstxtr::robots_resolve_matcher_profile_v1(matcher_backend, product_token)
  invisible(product_token)
}

#' Construct a robots evaluation context (ADR-009 §1, sitemap-spec §13.0)
#'
#' Bundles the three **independent** robots axes one allow/disallow evaluation
#' runs under. It is the carrier [validate_sitemap_robots()] accepts, and it is
#' deliberately separate from [ruleset_context()]: a Bing *sitemap* ruleset can
#' go with a Yandex *robots* context (ADR-009 §1). Only where you name no
#' crawler do the rules of an engine check for its own
#' ([robots_context_preset()]).
#'
#' - `product_token` — the robots.txt group used for **matching**: `"*"` for
#'   the catch-all group, or a crawler token such as `"Googlebot"`. This is not
#'   the HTTP request user-agent sitemapr fetches with. A token other than
#'   `"*"` must be an RFC 9309 identifier (ASCII letters, `_` and `-`), so
#'   `"Googlebot/2.1"` or a full `User-Agent` string is an error. `"*"` is
#'   evaluated as a crawler that no group names, which reads the `*` group: it
#'   is sent to `robotstxtr` as the reserved identifier `"sitemapr-catch-all"`,
#'   so a robots.txt group that names that identifier would decide it.
#' - `policy_ruleset` — whose rules say what the status of a robots.txt means.
#'   sitemapr takes "allowed" from a missing file only, and leaves other
#'   statuses without rules open: see "When robots.txt gives no decision".
#' - `matcher_backend` — which matcher decides a rule against a URL.
#'
#' The vocabulary for the last two belongs to the sibling `robotstxtr` package,
#' not to sitemapr, and each value is validated against the set the
#' **installed** build publishes on its engine contract — so an axis this
#' build cannot honor is rejected here rather than deep inside the engine.
#' `robotstxtr` is an optional dependency; when it is absent only the shape of
#' each axis is checked.
#'
#' When `robotstxtr` is installed the token is checked here with
#' `robotstxtr::robots_resolve_matcher_profile_v1()`, and a token the backend
#' refuses is an error (class `robotstxtr_unresolvable_matcher_profile`).
#' Without that check every URL would come back undecided and surface as
#' `ROBOTS_INDETERMINATE`. What a backend refuses depends on its published
#' `token_policy` and so on the installed `robotstxtr` release: 0.4.0 accepts
#' any well-formed token. [robots_context_preset()] carries tokens known to be
#' accepted.
#'
#' @section When robots.txt gives no decision:
#' A robots.txt that is missing (404 or 410) allows every address. Any other
#' answer without rules, such as the status 204, 206, 401, 403, 429 or 503, and
#' a timeout give `ROBOTS_INDETERMINATE`. That is so under every engine, also
#' where the engine's own rules would allow everything then, as those of Google
#' do for a 403 and those of Yandex for any status other than 200. What
#' sitemapr's requests get doesn't show what the engine's crawler gets.
#'
#' @param product_token The robots.txt group to match against: `"*"` (the
#'   default, the catch-all group) or an RFC 9309 identifier.
#' @param policy_ruleset The robots status-policy ruleset; defaults to
#'   `"google"`, the historical behavior of `validate_sitemap()`.
#' @param matcher_backend The robots matcher backend; defaults to `"google"`.
#' @return An object of class `sitemapr_robots_context`: a named list of the
#'   three axes.
#' @seealso [robots_context_preset()] for the per-engine presets,
#'   [validate_sitemap_robots()] for the entry point that accepts one, and
#'   [ruleset_context()] for the independent sitemap-source axes.
#' @export
#' @examples
#' robots_context()
#' robots_context(product_token = "Googlebot")
robots_context <- function(
  product_token = "*",
  policy_ruleset = "google",
  matcher_backend = "google"
) {
  check_robots_axis(product_token, "product_token")
  check_robots_product_token(product_token)
  check_robots_axis(policy_ruleset, "policy_ruleset")
  check_robots_axis(matcher_backend, "matcher_backend")
  if (robotstxtr_available()) {
    contract <- robotstxtr_engine_contract()
    check_robots_axis_value(
      policy_ruleset,
      "policy_ruleset",
      contract$robots_policy_rulesets
    )
    check_robots_axis_value(
      matcher_backend,
      "matcher_backend",
      contract$matcher_backends
    )
    check_robots_matcher_profile(product_token, matcher_backend)
  }
  structure(
    list(
      product_token = product_token,
      policy_ruleset = policy_ruleset,
      matcher_backend = matcher_backend
    ),
    class = "sitemapr_robots_context"
  )
}

# The preset table. Each entry is product_token / policy_ruleset /
# matcher_backend, in that order.
#
# `bing` pairs Bing's matcher with `assumed_rfc9309`, not robotstxtr's `bing`
# policy ruleset: Bing documents no robots.txt status policy, so `bing` is a
# documentation gap for every fetched status and would never decide anything
# (SITE-ubnaeanf). robotstxtr sanctions `assumed_rfc9309` for this pairing.
# `yandex` keeps its own ruleset, because Yandex does document one.
#
# The tokens are not decorative: under `bounded_profiles` a backend refuses
# anything outside its own vendor profiles. Yandex's profile accepts `"Yandex"`
# in every release, and `"YandexBot"` only where the policy is looser than that.
# robots_context() checks each token against its backend at construction, and a
# test also runs every preset end to end, for every backend the installed
# sibling reports as available.
robots_preset_table <- function() {
  list(
    google = list("Googlebot", "google", "google"),
    bing = list("Bingbot", "assumed_rfc9309", "bing"),
    yandex = list("Yandex", "yandex", "yandex"),
    rfc9309 = list("*", "rfc9309", "rfc9309")
  )
}

#' Supported [robots_context_preset()] names
#'
#' The engine presets of the naming bridge between the sitemap-ruleset and
#' robots-policy value sets (`docs/sitemap-spec.md` §13.0). `"google"` is
#' deliberately first so it is the default choice, matching the axis defaults
#' of [robots_context()].
#'
#' @return A character vector of the supported preset names.
#' @seealso [robots_context_preset()] to build one and [robots_context()] for
#'   the axes a preset expands to.
#' @export
#' @examples
#' robots_context_presets()
robots_context_presets <- function() {
  names(robots_preset_table())
}

#' Per-engine robots context preset (sitemap-spec §13.0)
#'
#' A construction-time preset selecting one engine's robots product token,
#' status policy and matcher together, so a caller need not know which token a
#' bounded matcher backend accepts. It is a thin wrapper over
#' [robots_context()]; every axis stays independently overridable by calling
#' that constructor directly.
#'
#' The preset's values are **expanded onto the returned context** rather than
#' re-derived at use time, so the result records exactly which product token,
#' policy ruleset and matcher backend the preset selected. The name is retained
#' on `$preset` for provenance.
#'
#' A preset selects a robots engine only. It does **not** select a sitemap
#' ruleset. The other way round, [validate_sitemap_ruleset()] and
#' [audit_sitemap()] check robots.txt under the rules of `"google"`, `"bing"` or
#' `"yandex"` with the preset of that name, unless you name a crawler (ADR-009
#' §1).
#'
#' The `bing` preset is the Bing matcher (token `"Bingbot"`) under RFC 9309
#' fetch rules, **not** a policy Bing documents: Bing publishes no robots.txt
#' status policy, so `robotstxtr`'s `"bing"` policy ruleset declines to decide
#' every fetched robots.txt, and the preset uses the explicit application
#' policy `"assumed_rfc9309"` instead. The context records that value, so
#' results never present the assumption as a Bing policy. The `yandex` preset
#' keeps `"yandex"` as its policy ruleset because Yandex does document one: a
#' 200 uses the rules, and any other status allows everything. sitemapr reports
#' less than that: see "When robots.txt gives no decision".
#'
#' Not every preset is runnable on every install. `robotstxtr` publishes a
#' `matcher_availability` per backend, and one reporting
#' `capability_unavailable` decides nothing — a context on it evaluates
#' cleanly but reports every URL as `ROBOTS_INDETERMINATE` rather than
#' guessing.
#'
#' @param preset A single preset name; see [robots_context_presets()]. Defaults
#'   to `"google"`.
#' @return An object of class `sitemapr_robots_context`, the same shape
#'   [robots_context()] returns, carrying the expanded axis values plus the
#'   `preset` name.
#' @inheritSection robots_context When robots.txt gives no decision
#' @seealso [robots_context()] for the general constructor and
#'   [validate_sitemap_robots()] for the entry point that accepts the result.
#' @export
#' @examples
#' robots_context_preset("google")
#'
#' # The EXPANDED values are readable back off the context.
#' yandex <- robots_context_preset("yandex")
#' yandex$product_token
#' yandex$matcher_backend
robots_context_preset <- function(preset = robots_context_presets()) {
  preset <- check_choice(preset, robots_context_presets())
  spec <- robots_preset_table()[[preset]]
  ctx <- robots_context(
    product_token = spec[[1L]],
    policy_ruleset = spec[[2L]],
    matcher_backend = spec[[3L]]
  )
  ctx$preset <- preset
  ctx
}

# --- One context per ruleset (#137) ------------------------------------------
#
# A run for several rulesets asks each engine's question for its own crawler, so
# its context has `each`: the axes of every ruleset, by name. All of them are
# decided on one request per site, and share its `rules`, `notes` and
# `settings`. A crawler that the caller names holds for every ruleset, and the
# context has no `each`.

# The context of a run for `rulesets` where the caller names no crawler: that of
# each engine is its preset. The sitemaps.org rules belong to no crawler, so
# they ask for the catch-all group.
robots_context_for <- function(rulesets) {
  each <- lapply(stats::setNames(nm = rulesets), function(ruleset) {
    if (identical(ruleset, run_manifest_baseline)) {
      robots_context()
    } else {
      robots_context_preset(ruleset)
    }
  })
  context <- each[[1L]]
  if (length(each) > 1L) {
    context$each <- each
  }
  context
}

# Every context that `context` stands for: one per ruleset, by name, or itself.
robots_contexts <- function(context) {
  if (is.null(context$each)) {
    return(list(context))
  }
  lapply(context$each, function(own) {
    context$each <- NULL
    context[robots_axes] <- own[robots_axes]
    context
  })
}

robots_axes <- c("product_token", "policy_ruleset", "matcher_backend")
