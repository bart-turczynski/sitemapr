# ADR-014: The run manifest

- Status: Accepted (2026-12-23)
- Date: 2026-12-24
- Deciders: Bart Turczyński (design agreed 2026-12-23, several rulesets added
  2026-12-24)
- Related: #63, #83, #84, `docs/findings-contract.md` ("The run manifest"),
  `docs/verification-traps.md` §6, ADR-009, ADR-012 §7

---

## Context

A findings table says what fired. It does not say whether a check that stayed
silent ran. The report needs that to tell "passed" from "never ran", and it read
it from seven separate attributes on the table: `layers_run`, `page_coverage`,
`ruleset_run`, `source_checks`, `loc_check`, `archive_encoding` and
`precap_totals`. Each had its own stamp, its own rule for several sources, or no
such rule at all. `precap_totals` had none, so with two sources over the cap the
report gave the first one's total, and the result depended on source order.

## Decision

1. **One owner.** `R/run-manifest.R` holds what a run checked on each source and
   what it missed: its shape, how sources are joined, the attribute, and the
   readers. The producers keep the meaning of what they record.
2. **One attribute.** `attr(x, "run_manifest")` holds everything. `layers_run`,
   `page_coverage`, `ruleset_run` and `source_checks` stay as documented views,
   written from it and never read back. `loc_check`, `archive_encoding` and
   `precap_totals`, which were never documented for users, are gone.
3. **An attribute, not columns.** The ten columns are the public contract, and a
   clean run has no row to hold a value.
4. **Per ruleset where rules differ.** Check outcomes and totals are kept per
   ruleset, `sitemaps.org` being the baseline. Layers and page coverage describe
   the documents, so all rulesets share them. Totals are also kept for the whole table, one per row: a row can
   fall under several rulesets, so their totals do not add up to it. The whole
   table's are kept per severity too, since one code can have several. A run has
   one ruleset today; #83 adds more without changing the shape. With several,
   `source_checks` gets a leading `ruleset` column.
5. **Joining.** The manifests of all sources are joined, those without findings
   included. Per-code totals
   are never added up, because two sources can report the same finding: they are
   set once, by the cap, on the joined and de-duplicated findings.
6. **Only recorded facts.** Silence proves nothing. A findings table without a
   manifest answers every question with "no evidence".
7. **Every stage says what it did.** A stage is a group of codes checked
   together; `R/check-stages.R` maps each active code to one, and a test fails
   on a code without a stage. For each source a stage records one of five
   states: checked, excluded (the check had nothing to look at), missed, stopped
   (this and every later stage missed), or not requested. All but the first
   carry a reason: the finding code that caused it, or a short phrase.
   `R/check-evidence.R` holds the rules. The map stays out of
   `findings-registry.csv`, which is shared with the sibling validator.
8. **The manifest gives the verdict.** `check_verdicts()`
   (`R/check-verdicts.R`) turns the evidence into one of five verdicts per code
   and ruleset: fired, passed, partly checked, not applicable, not run. The
   report and the printed audit only display them. "Passed" needs a completed
   check on at least one source and no gap on any other. "Not applicable" needs
   proof from every source that it has nothing to check. A finding always fires,
   with any gap named beside it. A source that says nothing about a stage counts
   as a gap. The ruleset comes first: a check of an engine the run did not select
   is not run, whatever its stage recorded. In non-strict mode the strict-only
   checks are not applicable to any source, unread ones included.
9. **The evidence is about one table.** The manifest keeps the number of rows of
   each code. A table whose rows changed after the run no longer matches, and
   shows only its own findings. A run without findings adds no rows, so binding
   one on cannot be noticed: `validate_sitemaps()` is the way to join runs.

10. **The settings of the call are recorded** (#82, 2026-12-25). `settings` has
   what decides which findings a call gives, as text by name: mode, ruleset and
   its revision, context, robots and page checks, where it started, `offline`,
   and the limits, those that only an option sets included. `compare_sitemap_audits()` reads them to tell a change of the
   site from a change of the settings. They belong to the call, not to a source,
   so they are added once, last. The request policy is left out, since it holds
   credentials, and so is the user agent.

11. **A run can apply several rulesets** (#83, 2026-12-25). An audit with engines
   has one `rulesets` entry per ruleset, each with its own check outcomes and
   totals, and `settings` names them all in `sitemap_ruleset`. Every engine's own table
   (its view) carries a manifest of its own ruleset only, the one
   `validate_sitemap_ruleset()` would give. The audit keeps the views in its
   attribute `ruleset_findings`, since the cap per code shortens the joined
   table and an engine's totals can't be read back from it.

12. **What the cap cuts is recorded for a comparison** (#155, 2026-12-26). For
   each capped code `cut` has the number of its rows, a digest of them, and a
   digest of the rows that were kept. With the first two,
   `compare_sitemap_audits()` tells whether anything changed that the tables do
   not show. The third says whether the table still has the rows that the cap
   kept: after an edit by hand the record no longer counts. A digest adds up
   the hashes of the rows (`R/row-digests.R`) and is not one hash of them all,
   since then the order of the rows would count, and the comparison could not
   prove that what it lists is all there is. Like the totals, `cut` is set once,
   on the joined findings. The URLs of a streamed audit have the same record per
   sitemap. It is an attribute of the `urls` table, next to
   `streamed_row_count`, since it is about those rows and not about checks.

## Consequences

- A new fact needs a field in `run_manifest()` and a joining rule in
  `run_manifest_combine()`, and no new attribute.
- `layers_run` keeps its documented meaning, and ADR-012 §7 still holds. The
  discovery layer is now recorded through the manifest.
- A new check needs a stage in `check_stages`, and its producer has to record
  that stage on every path, the ones that skip it included.
- The report infers nothing from URL rows or source records any more. A clean
  sitemap shows fewer checks as passed: those it has nothing for are "not
  applicable", and those that skip some input are "partly checked".
- Results saved by an earlier development version have no manifest, so a report
  built from one shows only what fired.
- Option not taken: a new column or a second table in the result. Either would
  change the contract for facts only the report reads.
