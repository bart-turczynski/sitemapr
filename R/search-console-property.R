# The properties of Search Console: what one is, and which addresses it covers
# (#132; sitemap-spec §12.1, quotes in §12.9).
#
# Google knows two kinds for a website. A domain property, `sc-domain:b.test`,
# "aggregates data for all subdomains, protocols, and subpaths". A URL-prefix
# property, `https://b.test/shop/`, "includes only URLs with the specified
# prefix, including the protocol". A name that is neither is refused: a check
# that ignored it, or read it as more than it is, would be wrong without a sign.

domain_property_re <- "^sc-domain:"

# `properties` as a data frame, a row for each: `domain` says which kind it is,
# `host` is that of a domain property, and `site` and `path` are those of a
# URL-prefix property. Stops at the first that is no property. All are parsed
# together, as Google allows 1,000 of them.
property_rules <- function(properties) {
  domain <- grepl(domain_property_re, properties, ignore.case = TRUE)
  rules <- data.frame(
    domain = domain,
    host = rep(NA_character_, length(domain)),
    site = rep(NA_character_, length(domain)),
    path = rep(NA_character_, length(domain))
  )
  if (any(domain)) {
    rules$host[domain] <- domain_property_hosts(properties[domain])
  }
  if (!all(domain)) {
    parsed <- prefix_property_parts(properties[!domain])
    rules[!domain, c("site", "path")] <- parsed
  }
  rules
}

# Stops with `why` where one of `properties` is `wrong`.
property_check <- function(properties, wrong, why) {
  if (!any(wrong)) {
    return(invisible(NULL))
  }
  first <- properties[wrong][[1L]]
  shown <- hide_login(first, address = TRUE)
  # A slash in a user name ends the host, so what follows is no login by the
  # standard, but it is one to the person who wrote it.
  shown <- sub("^([^:]*://)?.*:.*@", "\\1redacted:@", shown)
  ruleset_context_reject(sprintf(
    "`property_scope` cannot be \"%s\": %s",
    shown_value(escape_controls(shown, space = FALSE)),
    paste(why, collapse = " ")
  ))
}

# "Do not include the protocol (http/https) or a path (/some/path/) in your
# property definition", nor "a www prefix", and no public suffix. Search Console
# has no property for a name without a dot, which is a suffix or no public name.
domain_property_hosts <- function(properties) {
  name <- sub(domain_property_re, "", properties, ignore.case = TRUE)
  property_check(
    properties,
    !nzchar(name) | grepl("[][/\\\\?#@:%*[:space:]]", name),
    c(
      "a domain property is `sc-domain:` and a domain, without a protocol, a",
      "port, a path or a \"*\", such as \"sc-domain:example.com\"."
    )
  )
  # The quick reading of parse_url_adapter() does not say what a public suffix
  # is.
  parsed <- rurl_parse(paste0("https://", name))
  unusable <- !url_parse_usable(parsed$parse_status) | is.na(parsed$host)
  host <- parsed$host
  is_ip <- !is.na(parsed$is_ip_host) & parsed$is_ip_host
  property_check(
    properties,
    unusable | is_ip | grepl("^[.]|[.][.]|[.]$", host),
    "that is no domain."
  )
  suffix <- parsed$parse_status == "warning-public-suffix"
  property_check(
    properties,
    suffix | !grepl(".", host, fixed = TRUE),
    c(
      "that is a public suffix or has no suffix, and cannot be a property.",
      "Name a domain such as \"example.com\"."
    )
  )
  property_check(
    properties,
    grepl("^www[.].*[.]", host),
    c(
      "a domain property has no `www.`. Name the domain without it, or the",
      "address of the site, such as \"https://www.example.com/\"."
    )
  )
  host
}

# "Specify the full URL prefix for your property, including the final / mark."
# The mark may be left out where nothing follows the host.
prefix_property_parts <- function(properties) {
  property_check(
    properties,
    !grepl("^https?://", properties, ignore.case = TRUE),
    c(
      "write a URL-prefix property as in Search Console, such as",
      "\"https://example.com/\", and a domain property as",
      "\"sc-domain:example.com\"."
    )
  )
  parsed <- parse_url_adapter(properties)
  usable <- url_parse_usable(parsed$parse_status) & !is.na(parsed$host)
  property_check(properties, !usable, "that address cannot be read.")
  login <- !is.na(parsed$user) & nzchar(parsed$user) | parsed$has_password
  # As in "https://us/er:pw@b.test/". No property has a host without a dot.
  no_site <- !grepl(".", parsed$host, fixed = TRUE)
  login <- login | no_site & grepl("://.*:.*@", properties)
  property_check(properties, login, "leave out the login.")
  path <- parsed$path
  path[is.na(path) | !nzchar(path)] <- "/"
  property_check(
    properties,
    grepl("[?#]", properties) | !endsWith(path, "/"),
    c(
      "a URL-prefix property ends with \"/\", such as",
      "\"https://example.com/shop/\"."
    )
  )
  data.frame(site = url_origin(parsed), path = path)
}

# Which of the parsed addresses are in one of `properties`? "Any URLs that begin
# with this prefix are included in that property", and a domain property has the
# domain and its subdomains "on http, https, and ftp". Google says nothing of a
# port: an address with another one does not begin with the prefix, and a domain
# has all of them.
property_covers <- function(properties, parsed) {
  site <- url_origin(parsed)
  path <- as.character(parsed$path)
  path[is.na(path) | !nzchar(path)] <- "/"
  host <- as.character(parsed$host)
  web <- parsed$scheme %in% c("http", "https", "ftp")
  covered <- rep(FALSE, length(site))
  rules <- property_rules(properties[!is.na(properties)])
  for (own in rules$host[rules$domain]) {
    below <- endsWith(host, paste0(".", own))
    covered <- covered | web & !is.na(host) & (host == own | below)
  }
  for (i in which(!rules$domain)) {
    in_folder <- startsWith(path, rules$path[[i]])
    covered <- covered | site == rules$site[[i]] & in_folder
  }
  covered & !is.na(covered)
}
