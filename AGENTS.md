# sitemapr

R package: parses XML, text and index sitemaps into tibbles; validates against Sitemap Protocol 0.9, W3C and RFC standards.

## Verification

Gate: local
Verify: .fleet-ci/gate auto
Manual tests: set `NOT_CRAN=true` (plain `Rscript` `test_file()` or `test_dir()` leaves it unset and skips most files).

## Vocabulary

Finding: reason-coded validation result; `docs/findings-registry.csv` mirrors `inst/findings-registry.csv` byte-identically.
Layer: pipeline stage A–F, shared across code, docs and issues.
Corpus: `tests/testthat/fixtures/corpus/` byte-sensitive BOM, CRLF and UTF-16 fixtures; leave bytes unchanged.

## Rules

Planning notes: `_scratch/` (gitignored). Git follows the agent-workflow skill.
Issues: [sitemapr GitLab Issues](https://gitlab.com/bart-turczynski/sitemapr/-/work_items); cross-repository work: seor's tracker. New issue: `confidential=true`; one status label, `status-todo` or `status-in-progress`. fp: read-only archive.
Frozen tests: no new `tests/testthat/*.feature` files or scenarios; write plain testthat tests, replacing and deleting blocking scenarios.
`NEWS.md`: one terse line per user-visible change; cite standard clause, max one issue/MR ref, no housekeeping or Internal section (`scripts/check-news.py`).

## Docs

For CI tiers, hooks, untouched-tree gate failures, CRAN test set and migration gaps, see design/ci.md.
For hygiene hooks, gate checks, backups and the issue tracker, see docs/repo-hygiene.md.
For the layer model and output contracts, see docs/architecture.md.
For finding codes, the registry mirror and the layer vocabulary, see docs/findings-contract.md.
For run manifests and traps that made a gate report the wrong answer, see docs/verification-traps.md.
For settled design decisions, see docs/decisions/.
