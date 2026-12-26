# sitemapr's CRAN release deltas

Follow the fleet checklist,
[seor `design/release-checklist.md`](https://gitlab.com/bart-turczynski/seor/-/blob/main/design/release-checklist.md).
sitemapr's deltas:

- **Step 1: ssrfr 1.1.0 and robotstxtr 0.4.0 reach CRAN first**, in that order
  (seor ADR 0016). `DESCRIPTION` pins a commit of each under `Remotes:`, and
  both must lead to one ssrfr commit, or pak stops. Once both are on CRAN, drop
  the pins and the `Remotes:` field with them (SEOR-jkmrvikj), and set
  `robotstxtr (>= 0.4.0)` in `Suggests`. Then `robotstxtr_install_hint()`
  (`R/robots-validate.R`) gives `install.packages("robotstxtr")`: until 0.4.0
  is on CRAN, that command installs 0.3.1, which is too old.
- **Step 4: `cran-comments.md` describes the state before Step 1.** Its
  `Remotes` and `Suggests` note items and its Dependencies section are
  written for the time before robotstxtr 0.4.0 is on CRAN. Once Step 1 is done,
  finalize them against `DESCRIPTION`, and update the check results to the
  final pre-submission runs (SITE-notumkrs).
- **Step 14: the first release creates sitemapr's first Zenodo record.** No
  sitemapr record exists yet (Zenodo search, 2026-10-22), so the GitHub
  Release starts a new concept DOI. Before it, the owner checks that the
  mirror is ON in Zenodo's GitHub settings. No record is linked to the
  mirror's repository id: `zenodo.org/badge/latestdoi/1282558407` answers 404.
