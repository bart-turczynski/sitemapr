# Page `<loc>` length pilot

Run from the checkout root with Python 3.8+ (standard library only). The first
command tests the verifier without R. The second uses R, the package imports,
`pkgload` and `jsonlite` to check this checkout offline.

```sh
python3 tools/loc-length/test_verify.py
python3 tools/loc-length/verify.py Rscript --vanilla tools/loc-length/adapter.R
```

Expect 11 rejected mutations and an `OK` from the Python tests, including a
positive control that checks the exact request. The R run should print

```text
PASS: 3 page loc cases (2047, 2048, 2049), schema and protocol
```

These are standalone development checks outside the package gate.

## What decides the result

[The bundled schema](../../inst/schemas/sitemap.xsd) sets an inclusive
`tLoc` maximum of 2,048. The [Sitemaps 0.9 XML tag definitions](https://www.sitemaps.org/protocol.html#xmlTagDefinitions)
require a page `<loc>` shorter than 2,048 characters. The baseline
[findings registry](../../docs/findings-registry.csv) supplies the codes
and severities. Keep [cases.json](cases.json) hand-authored from these
sources. Never refresh it from adapter output. The verifier checks the
schema's SHA-256 before invoking the adapter.

| ID | ASCII characters | Schema | Protocol |
|---|---:|---|---|
| below | 2,047 | valid | no finding |
| at | 2,048 | valid | URL too long (warning) |
| above | 2,049 | invalid (warning) | URL too long (warning) |

## Adapter contract

Replace the command after `verify.py` to check another implementation.
It runs once at the checkout root. Read one UTF-8 JSON array from stdin,
in case order. Each object has only `id` and `xml`. For each page the
verifier pads `prefix` on the right with `pad` to the given whole URL
length and concatenates `before`, that URL and `after`. The resulting XML
is ASCII, with no BOM or trailing newline.

Check each document against the pinned schema and apply the baseline page
URL rules even when schema validation fails. Write one UTF-8 JSON array to
stdout in the same order. Return exactly `id`, `schema` and `protocol` per
case. Each layer holds an array of findings with `code` and `severity`,
empty on success. Use stderr for diagnostics and exit nonzero on failure.
The verifier stops at the first differing result or field in the order
`id`, `schema`, `protocol`. It also fails on missing or surplus results.
