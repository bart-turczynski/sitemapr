# ADR-015: The children of a local index, and the offline mode

- Status: Accepted (2026-12-25)
- Date: 2026-12-25
- Deciders: Bart Turczyński (§1 and the default, 2026-12-23; §2 to §5 were
  settled while building and are open to his veto)
- Related: #69, #63, ADR-003 §2, ADR-009, ADR-014, `docs/architecture.md` §3,
  `docs/findings-contract.md` ("Index codes")

---

## Context

The sitemaps an index lists were read only when the index itself came from a
URL. An index opened from a file, such as one a crawler wrote to disk, had its
own document checked and nothing else, and only `read_sitemap()` said so. The
reason in the code was that a file has no origin to fetch children from. But
each `<loc>` is a complete address of its own.

## Decision

1. **Online is the default, and a URL always means the web.** The children of an
   index are fetched wherever the index came from, through the same code, with
   the same protections and limits (`expand_source()`). A child that cannot be
   fetched gets the usual finding. A file with a child's name next to the index
   is never used in its place, and a `<loc>` that is a path or a `file:` URL is
   refused as in an index from the web: a sitemap cannot make the package open
   a file. The caller passes such files as sources of their own. `sources()`
   and `source_sitemap` name the address each child was read from.
2. **`offline = TRUE` keeps a call to the files at hand.** The reading,
   validating, auditing and reporting functions have the argument, last, with
   the default `FALSE`. What cannot be done offline stops the call before
   anything is read, with a `sitemapr_offline` error: a source given as a URL
   or as a bare name that no file has, `check_robots`, `inspect_pages`, and an
   audit from a site root. The two robots functions always fetch a robots.txt,
   so they do not have the argument. There is no option for it: an option would be out of sight of a
   call that has a URL, and would have to stop the functions that exist to fetch.
3. **The notice is a finding.** Offline, an index that lists sitemaps gets
   `INDEX_CHILDREN_NOT_READ`: `info` and about the run, like the traversal
   budgets, since the index has no fault. `read_sitemap()` has a problem with
   the same words. The run manifest records every stage from the fetch on as
   stopped by that code, so the report shows those checks as partly checked or
   not run (ADR-014 §7).
4. **A file has no origin, so credentials stay at home.** ADR-003 §2 sends the
   request policy's credentials only to the origin of the URL the caller passed.
   For a local index there is none, so its children, and the pages those list,
   are fetched without them. The file picks the hosts, so any other header goes
   out only if `carry` names it: an API key can have any name. The pages that a
   local `urlset` lists itself keep them, as ADR-003 says: the caller chose that
   file's contents.
5. **What still needs the address of the index.** Whether an engine takes a child
   from this index (`INDEX_CHILD_OUT_OF_SCOPE`) depends on where the index is
   published, which a file does not say. The check is recorded as missed. The
   page scope of a child's own URLs needs only the child's address, and runs.

## Consequences

- Reading, validating or auditing a local index now sends requests. A caller who
  wants none says `offline = TRUE`.
- A local index can list itself by its published address. The copy on the web is
  then read as a nested index, since nothing says that it is the same document.
- No test, example or vignette goes online: they pass `offline = TRUE` or fetch
  from a fake server, and the tests' transport refuses any other host.
- `expand_index()` takes the path of a local index as its root, as rows, problems
  and findings do.

## Alternatives considered

- **Use a same-named file next to the index.** Rejected (Bart): the result would
  depend on what else is in the folder.
- **Offline as the default for a local index.** Rejected (Bart): the common wish
  is to check the sitemaps, and silence about them was the defect.
- **Drop the robots and page checks offline and note it.** Rejected: the caller
  asked for them by name in the same call, so a stop is clearer than a report
  without them.
