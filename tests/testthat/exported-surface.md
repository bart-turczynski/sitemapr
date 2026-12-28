# What sitemapr exports

Every exported function with its arguments in their order, and one meaning for
each name. `test-exported-surface.R` compares the package with both tables, so a
change of the surface is a change of this file.

The rules (#149):

- A function that does work starts with a verb. An accessor is `audit_<part>` or
  `sitemap_<part>`. A function that makes a setting has the name of the argument
  that takes it, such as `page_limits()`.
- What people give by its place comes before `...`, and all else after it. A
  constructor has no `...`: all its arguments may be given by place.
- One name has one meaning and one default. The exceptions are in the last table.

## Functions

| Function | Arguments |
|---|---|
| `audit_findings` | `x, ruleset` |
| `audit_problems` | `x` |
| `audit_sitemap` | `x, ..., from, checks, mode, ruleset_context, robots_user_agent, robots_context, use_robots, use_known_paths, robots_txt, collect, on_urls, coverage, user_agent, limits, index_limits, policy, max_active, offline` |
| `audit_sources` | `x` |
| `audit_tree` | `x` |
| `audit_unchanged` | `x` |
| `audit_urls` | `x` |
| `compare_sitemap_audits` | `old, new, ..., coverage` |
| `discover_sitemaps` | `x, from, ..., use_robots, use_known_paths, robots_txt, user_agent, limits, index_limits, policy, max_active` |
| `discover_sitemaps_from_bytes` | `bytes, source_url, ..., user_agent, limits, index_limits, policy` |
| `fetch_limits` | `timeout, max_redirects, max_bytes` |
| `index_limits` | `max_depth, max_children, max_total_sitemaps, max_total_urls` |
| `page_limits` | `max_pages, max_requests, max_bytes, max_page_bytes, max_seconds` |
| `probe_url` | `url, ..., user_agent, limits, policy` |
| `read_sitemap` | `x, ..., user_agent, limits, index_limits, policy, max_active, offline` |
| `read_sitemaps` | `x, ..., user_agent, limits, index_limits, policy, max_active, offline` |
| `report_sitemap` | `x, output, ..., mode, urls, findings, audit, title, user_agent, limits, index_limits, policy, offline` |
| `request_auth_basic` | `username, password` |
| `request_auth_bearer` | `token` |
| `request_policy` | `headers, auth, retry, throttle, max_active, carry, safety_level, fetch_allow_ranges` |
| `request_retry` | `max_tries, statuses, backoff_min, backoff_max, retry_on_failure` |
| `request_throttle` | `min_interval, requests, window` |
| `robots_context` | `product_token, policy_ruleset, matcher_backend` |
| `robots_context_preset` | `preset` |
| `robots_context_presets` | none |
| `ruleset_context` | `submission_channel, discovery_provenance, property_scope, authority_evidence` |
| `ruleset_context_child` | `submission_channel, discovery_provenance, property_scope, authority_evidence` |
| `ruleset_context_gsc` | `property` |
| `ruleset_context_robots` | none |
| `ruleset_revision` | `ruleset` |
| `sitemap_audit` | `urls, findings, sources, problems, tree` |
| `sitemap_contract` | none |
| `sitemap_problems` | `x` |
| `sitemap_rulesets` | none |
| `sitemap_sources` | `x` |
| `validate_sitemap` | `x, ..., mode, user_agent, limits, index_limits, policy, check_robots, robots_user_agent, inspect_pages, page_sample, page_mode, page_limits, page_user_agent, offline` |
| `validate_sitemap_robots` | `x, robots_context, ..., mode, user_agent, limits, index_limits, policy, inspect_pages, page_sample, page_mode, page_limits, page_user_agent` |
| `validate_sitemap_ruleset` | `x, sitemap_ruleset, ruleset_context, ..., mode, user_agent, limits, index_limits, policy, check_robots, robots_user_agent, robots_context, inspect_pages, page_sample, page_mode, page_limits, page_user_agent, offline` |
| `validate_sitemaps` | `x, ..., mode, user_agent, limits, index_limits, policy, check_robots, robots_user_agent, inspect_pages, page_sample, page_mode, page_limits, page_user_agent, offline` |
| `validate_sitemaps_robots` | `x, robots_context, ..., mode, user_agent, limits, index_limits, policy, inspect_pages, page_sample, page_mode, page_limits, page_user_agent` |
| `validate_sitemaps_ruleset` | `x, sitemap_ruleset, ruleset_context, ..., mode, user_agent, limits, index_limits, policy, check_robots, robots_user_agent, robots_context, inspect_pages, page_sample, page_mode, page_limits, page_user_agent, offline` |

## Arguments

| Name | Meaning |
|---|---|
| `audit` | A `sitemap_audit()` |
| `auth` | A login, from `request_auth_basic()` or `request_auth_bearer()` |
| `authority_evidence` | What allows URLs of another site |
| `backoff_max` | The longest wait before another try, in seconds |
| `backoff_min` | The shortest wait before another try, in seconds |
| `bytes` | The content of a sitemap or a robots.txt |
| `carry` | Where the caller's headers and login may go |
| `check_robots` | Whether to check the URLs against robots.txt |
| `checks` | What to check, as names |
| `collect` | Whether to keep the rows of the URLs |
| `coverage` | Whether to keep, or compare, what was looked at |
| `discovery_provenance` | How the sitemap was found |
| `fetch_allow_ranges` | Private address ranges that may be read |
| `findings` | A table of findings |
| `from` | Whether `x` is a sitemap or the root of a site |
| `headers` | Request headers, by name |
| `index_limits` | An `index_limits()` |
| `inspect_pages` | Whether to read the listed pages |
| `limits` | A `fetch_limits()` |
| `matcher_backend` | What matches the rules |
| `max_active` | The number of requests at once |
| `max_bytes` | The most bytes to read |
| `max_children` | Sitemaps of one index |
| `max_depth` | Levels of nested indexes |
| `max_page_bytes` | Bytes of one page |
| `max_pages` | Pages to inspect |
| `max_redirects` | Redirects of one request |
| `max_requests` | Requests of a page inspection |
| `max_seconds` | Seconds of a page inspection |
| `max_total_sitemaps` | Sitemaps of the whole call |
| `max_total_urls` | URLs of the whole call |
| `max_tries` | Tries of one request |
| `min_interval` | Seconds between two requests |
| `mode` | `strict` or `non-strict` |
| `new` | The later audit |
| `offline` | Whether network access is refused |
| `old` | The earlier audit |
| `on_urls` | A function that gets the rows of each sitemap |
| `output` | The file to write the report to |
| `page_limits` | A `page_limits()` |
| `page_mode` | `sample` or `full` |
| `page_sample` | The number of pages to inspect |
| `page_user_agent` | The User-Agent for pages |
| `password` | The password of a login |
| `policy` | A `request_policy()` |
| `policy_ruleset` | Whose reading of robots.txt holds |
| `preset` | The name of a preset |
| `problems` | A table of problems |
| `product_token` | The name of a crawler in robots.txt |
| `property` | One or more Search Console properties |
| `property_scope` | The kind of Search Console property |
| `requests` | Requests per `window` |
| `retry` | A `request_retry()` |
| `retry_on_failure` | Whether to try again without an answer |
| `robots_context` | A `robots_context()` |
| `robots_txt` | The text of a robots.txt to use instead of the site's own |
| `robots_user_agent` | The crawler that robots.txt is asked for |
| `ruleset` | The name of one ruleset, such as `google` |
| `ruleset_context` | A `ruleset_context()` |
| `safety_level` | How strict the network guard is |
| `sitemap_ruleset` | The name of the ruleset to validate under |
| `source_url` | The address that `bytes` came from |
| `sources` | A table of sources |
| `statuses` | HTTP statuses to try again |
| `submission_channel` | How the sitemap was submitted |
| `throttle` | A `request_throttle()` |
| `timeout` | Seconds for one request |
| `title` | The title of the report |
| `token` | A bearer token |
| `tree` | A table of the sitemaps found |
| `url` | One address |
| `urls` | A table of URLs |
| `use_known_paths` | Whether to try the usual addresses |
| `use_robots` | Whether to look in robots.txt for sitemaps |
| `user_agent` | The User-Agent of the requests |
| `username` | The name of a login |
| `window` | Seconds that `requests` is counted over |
| `x` | What the function is about: a source to read, or a result to look into |

## Names with more than one default

| Name | Why |
|---|---|
| `discovery_provenance` | `ruleset_context_child()` is `ruleset_context()` for a sitemap that an index lists |
| `from` | `discover_sitemaps()` starts at the root of a site, and `audit_sitemap()` at a sitemap |
| `max_bytes` | One sitemap in `fetch_limits()`, all pages together in `page_limits()` |
| `robots_user_agent` | Without a ruleset it is `*`; with one, NULL stands for the engine's own crawler |
| `ruleset` | `audit_findings()` gives the findings of all rulesets without it |
