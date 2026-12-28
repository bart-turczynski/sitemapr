# Per-engine validation context data layer (ADR-009 §1, sitemap-spec §12.0/
# §12.1). This file is the pure vocabulary layer: the `sitemap_ruleset` engine
# axis, its published revision, and the four independent per-source context
# axes. It defines value sets, constructors, and validators only; it does NOT
# wire anything into the validation pipeline (that is a later slice) and it does
# NOT evaluate scope or authority (S4/S5 own that).

# Raise the shared invalid-context abort, mirroring request_policy_reject(). One
# classed condition (`sitemapr_invalid_ruleset_context`) covers every context
# constructor so a caller can catch a single class.
ruleset_context_reject <- function(message) {
  abort(message, class = "sitemapr_invalid_ruleset_context")
}

# --- The sitemap_ruleset engine axis (§12.0) --------------------------------

#' Supported `sitemap_ruleset` values
#'
#' The engine axis of the ADR-009 validation context: the sitemaps.org baseline
#' plus the opt-in `google`, `bing`, and `yandex` overlays (sitemap-spec §12.0).
#' `sitemapr` owns this value set and it is extensible; this accessor is the one
#' canonical source vector every ruleset-aware surface validates against. The
#' baseline `"sitemaps.org"` is deliberately first so it is the default choice.
#'
#' @return A character vector of the supported ruleset names, baseline first.
#' @seealso [ruleset_revision()] for the published revision of a ruleset and
#'   [ruleset_context()] for the per-source context axes.
#' @export
#' @examples
#' sitemap_rulesets()
sitemap_rulesets <- function() {
  c("sitemaps.org", "google", "bing", "yandex")
}

# Validate a single `sitemap_ruleset` value against the canonical set and return
# it unchanged. Factored out so callers (e.g. ruleset_revision()) share one
# membership check instead of repeating the value set.
check_sitemap_ruleset <- function(ruleset) {
  if (!is.character(ruleset) || length(ruleset) != 1L || is.na(ruleset)) {
    ruleset_context_reject("`ruleset` must be a single ruleset name.")
  }
  if (!ruleset %in% sitemap_rulesets()) {
    ruleset_context_reject(
      sprintf(
        "`ruleset` must be one of %s.",
        toString(sitemap_rulesets())
      )
    )
  }
  ruleset
}

# Published revision string per ruleset (ADR-009 §1/§7) for cross-repo pinning.
# One documented constant map is the single source of truth. All four rulesets
# last changed together, when the severity levels were defined by what is lost
# (2026-12-24, #80); they share that date-stamped revision until an overlay's
# own rules change, as google's did for cross-site submissions (2026-12-25,
# #120, #121).
ruleset_revisions <- function() {
  c(
    "sitemaps.org" = "2026-12-24",
    "google" = "2026-12-25",
    "bing" = "2026-12-24",
    "yandex" = "2026-12-24"
  )
}

#' Published revision of a `sitemap_ruleset`
#'
#' Returns the published revision string for a ruleset (ADR-009 §1/§7) so
#' cross-repo consumers can pin a compatible version. The revisions live in one
#' documented constant map (a single source of truth); a ruleset's revision
#' advances only when that ruleset's own rules change.
#'
#' @param ruleset A single `sitemap_ruleset` name; see [sitemap_rulesets()].
#'   Defaults to the baseline `"sitemaps.org"`.
#' @return A length-1 character revision string.
#' @seealso [sitemap_rulesets()] for the value set.
#' @export
#' @examples
#' ruleset_revision()
#' ruleset_revision("yandex")
ruleset_revision <- function(ruleset = sitemap_rulesets()) {
  ruleset <- check_choice(ruleset)
  ruleset_revisions()[[ruleset]]
}

# --- The four per-source context axes (§12.1) -------------------------------

# Value sets for the per-source axes. Each is one canonical source vector with
# its neutral value first so it is the constructor default. `discovered` is
# deliberately NOT a submission value (§12.1); authority evidence is structured,
# never boolean (§12.1).
submission_channels <- function() {
  c("absent", "search_console_api", "webmaster_tools", "user", "import")
}

discovery_provenances <- function() {
  c(
    "organic",
    "robots_txt_reference",
    "supplied",
    "guessed_path",
    "index_child",
    "archive_derived"
  )
}

authority_evidence_values <- function() {
  c(
    "absent",
    "verified_property_set",
    "target_host_robots_reference",
    "same_location_default",
    "conflicting"
  )
}

# Validate `property_scope`: the verified properties of a submission, each as
# Search Console names it (R/search-console-property.R), or NA for none. It does
# not by itself grant authority beyond those properties (§12.1).
check_property_scope <- function(property_scope) {
  if (length(property_scope) == 1L && is.na(property_scope)) {
    return(NA_character_)
  }
  named <- is.character(property_scope) && length(property_scope) > 0L
  if (!named || !all(nzchar(property_scope) & !is.na(property_scope))) {
    ruleset_context_reject(paste(
      "`property_scope` must be NA or the names of Search Console properties,",
      "such as \"https://example.com/\" or \"sc-domain:example.com\"."
    ))
  }
  property_scope <- readable_text(unname(property_scope))
  if (anyNA(property_scope)) {
    ruleset_context_reject("`property_scope` must be valid UTF-8 text.")
  }
  property_rules(property_scope)
  property_scope
}

#' Construct a per-source validation context (ADR-009 §1, §12.1)
#'
#' Bundles the four **independent** per-source context axes into a validated
#' object. There is deliberately no single `profile` scalar (ADR-009 §1);
#' `profile` stays reserved for the XSD schema-profile sense. Each axis carries
#' its own exact, extensible value set (`sitemapr` owns them):
#'
#' - `submission_channel` — how the artifact was submitted. `"discovered"` is
#'   **not** a submission value and is rejected; a child that inherits no
#'   submission facts is `"absent"`.
#' - `discovery_provenance` — how the artifact was found. A robots.txt reference
#'   used as cross-site trust is distinct from robots.txt *discovery*.
#' - `property_scope` — the verified Search Console properties a submission is
#'   bound to, or `NA`; it does not by itself grant authority beyond them.
#' - `authority_evidence` — **structured, never boolean**: the kind of evidence
#'   that establishes cross-site authority for this source.
#'
#' These are facts about the source you pass. For a sitemap index they hold for
#' the sitemaps it lists too, because Google takes them as submitted with it: an
#' index is "a way to submit many sitemaps at once", as Google's page "Manage
#' your sitemaps with sitemap index files" has it. No rule of Bing or Yandex
#' depends on them. To check a listed sitemap as one that was not submitted,
#' pass it alone, with [ruleset_context_child()].
#' This constructor is the pure data layer; it does not evaluate scope or
#' authority.
#'
#' Two values change a finding today, both under `"google"`, as they allow URLs
#' of another site than the sitemap's: `submission_channel =
#' "search_console_api"`, alone or with `authority_evidence =
#' "verified_property_set"`, and `authority_evidence =
#' "target_host_robots_reference"`. [ruleset_context_gsc()] and
#' [ruleset_context_robots()] set them for you. A sitemap that you submit by
#' hand in Search Console is the first case too. All other values are only
#' recorded with the findings.
#'
#' @param submission_channel One of `search_console_api`, `webmaster_tools`,
#'   `user`, `import`, or `absent` (default). `"discovered"` is rejected.
#' @param discovery_provenance One of `organic` (default),
#'   `robots_txt_reference`, `supplied`, `guessed_path`, `index_child`, or
#'   `archive_derived`.
#' @param property_scope The verified Search Console properties, one or several,
#'   as [ruleset_context_gsc()] describes them, or `NA` (default).
#' @param authority_evidence One of `absent` (default), `verified_property_set`,
#'   `target_host_robots_reference`, `same_location_default`, or `conflicting`.
#' @return An object of class `sitemapr_ruleset_context`: a named list of the
#'   four axes, the shape the findings `context` list-column carries
#'   (`docs/findings-contract.md`).
#' @seealso [ruleset_context_child()] for a listed sitemap on its own, and
#'   [sitemap_rulesets()] for the engine axis.
#' @export
#' @examples
#' ruleset_context()
#' ruleset_context(
#'   submission_channel = "search_console_api",
#'   property_scope = "https://example.com/",
#'   authority_evidence = "verified_property_set"
#' )
ruleset_context <- function(
  submission_channel = "absent",
  discovery_provenance = "organic",
  property_scope = NA_character_,
  authority_evidence = "absent"
) {
  submission_channel <- check_choice(submission_channel, submission_channels())
  discovery_provenance <- check_choice(
    discovery_provenance,
    discovery_provenances()
  )
  authority_evidence <- check_choice(
    authority_evidence,
    authority_evidence_values()
  )
  structure(
    list(
      submission_channel = submission_channel,
      discovery_provenance = discovery_provenance,
      property_scope = check_property_scope(property_scope),
      authority_evidence = authority_evidence
    ),
    class = "sitemapr_ruleset_context"
  )
}

#' Context for a sitemap that an index lists, checked alone (ADR-009 §1, §12.1)
#'
#' For a sitemap that you found in an index and pass by itself, when neither the
#' sitemap nor that index was submitted. This helper takes **no parent
#' context**, so the context has only the sitemap's own evidence. The defaults
#' say that there is none: no submission (`submission_channel = "absent"`),
#' found as an index child (`discovery_provenance = "index_child"`), no bound
#' property, and no authority evidence (`authority_evidence = "absent"`). Supply
#' the sitemap's own evidence with the arguments.
#'
#' When you check a whole index, give the index's own context with
#' [ruleset_context()] or [ruleset_context_gsc()]: it holds for the sitemaps the
#' index lists too. This is the pure data layer; it does **not** evaluate scope
#' or authority.
#'
#' @inheritParams ruleset_context
#' @return An object of class `sitemapr_ruleset_context` built solely from the
#'   child's own evidence.
#' @seealso [ruleset_context()] for the general constructor.
#' @export
#' @examples
#' # A listed sitemap with no evidence of its own.
#' ruleset_context_child()
#'
#' # A child that was submitted to a verified property of its own.
#' ruleset_context_child(
#'   submission_channel = "search_console_api",
#'   property_scope = "https://cdn.example.com/",
#'   authority_evidence = "verified_property_set"
#' )
ruleset_context_child <- function(
  submission_channel = "absent",
  discovery_provenance = "index_child",
  property_scope = NA_character_,
  authority_evidence = "absent"
) {
  ruleset_context(
    submission_channel = submission_channel,
    discovery_provenance = discovery_provenance,
    property_scope = property_scope,
    authority_evidence = authority_evidence
  )
}

#' Search Console submission context preset (ADR-009 spec 12.1)
#'
#' A construction-time preset for a Google Search Console submission. It bundles
#' the three per-source axes a GSC submission implies into one coherent context
#' so a caller need not hand-set each one: `submission_channel =
#' "search_console_api"`, `authority_evidence = "verified_property_set"`, and
#' the verified `property_scope` the submission is bound to. For an index it
#' holds for the sitemaps it lists too. It is a thin
#' wrapper over [ruleset_context()]; every axis stays independently overridable
#' by calling [ruleset_context()] directly.
#'
#' @section What a property covers:
#' Under `google`, pages and listed sitemaps on another site than the file you
#' submit are accepted where one of your properties covers them:
#'
#' - A domain property, `"sc-domain:example.com"`, covers the domain and all its
#'   subdomains, on `http`, `https` and `ftp`, any port and any path. It is
#'   written without `www.`, and `"sc-domain:shop.example.com"` covers nothing
#'   of `example.com` itself.
#' - A URL-prefix property, `"https://example.com/shop/"`, covers the addresses
#'   that start with it. `http` is another property than `https`, and so are
#'   `www.example.com`, any other subdomain and any other port.
#'
#' Any other text is an error, such as `"example.com"`, which says neither. The
#' rules are those of Google's page "Add a website or platform property to
#' Search Console".
#'
#' On the site of the submitted file itself, Google accepts pages in every
#' folder, whatever the properties.
#'
#' @param property The verified Search Console properties of the sites whose
#'   pages, or whose listed sitemaps, are on another site than the file you
#'   submit: one or several, each written as in Search Console. Required: it
#'   cannot be inferred.
#' @return An object of class `sitemapr_ruleset_context`, the same shape
#'   [ruleset_context()] returns.
#' @seealso [ruleset_context()] for the general constructor and its axes.
#' @export
#' @examples
#' ruleset_context_gsc("https://example.com/")
#'
#' # A sitemap with the pages of several sites.
#' ruleset_context_gsc(c("sc-domain:example.com", "https://example.org/shop/"))
ruleset_context_gsc <- function(property) {
  ruleset_context(
    submission_channel = "search_console_api",
    authority_evidence = "verified_property_set",
    property_scope = property
  )
}

#' Cross-host robots.txt submission context preset (ADR-009 spec 12.1)
#'
#' A construction-time preset for a sitemap found via, and trusted via, a target
#' host's `robots.txt`. It bundles both senses into one coherent context: the
#' trust (authority) sense on `authority_evidence =
#' "target_host_robots_reference"` and the discovery sense on
#' `discovery_provenance = "robots_txt_reference"`, keeping the two distinct. It
#' is a thin wrapper over [ruleset_context()]; every axis stays independently
#' overridable by calling [ruleset_context()] directly.
#'
#' @section What it covers:
#' Under `google` the pages of the sitemap may then be on another site than the
#' sitemap itself. On the sitemap's own site they must still be in its folder or
#' below it: Google waives that only for a sitemap submitted through Search
#' Console ([ruleset_context_gsc()]). The sitemaps that an index lists may be on
#' another site too, by a path in the folder of the index or below it.
#'
#' **You answer for which site that is.** A `robots.txt` speaks for its own site
#' alone, and this context doesn't say whose `robots.txt` it is, so pages on
#' every other site are accepted. Use it only when the `robots.txt` of each site
#' whose pages are listed names this sitemap, or the index that lists it. For
#' example, a line in `https://example.com/robots.txt` covers no page of
#' `https://www.example.com`. Google asks for a sitemap of its own for each
#' site.
#'
#' @return An object of class `sitemapr_ruleset_context`, the same shape
#'   [ruleset_context()] returns.
#' @seealso [ruleset_context()] for the general constructor and its axes.
#' @export
#' @examples
#' ruleset_context_robots()
ruleset_context_robots <- function() {
  ruleset_context(
    authority_evidence = "target_host_robots_reference",
    discovery_provenance = "robots_txt_reference"
  )
}
