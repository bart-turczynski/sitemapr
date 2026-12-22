"""Compare one offline page-loc run with the independently authored cases."""

import hashlib
import json
from pathlib import Path
import subprocess
import sys


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BOUNDARIES = [("below", 2047), ("at", 2048), ("above", 2049)]


def inputs(spec):
    schema = (ROOT / spec["schema"]).read_bytes()
    if hashlib.sha256(schema).hexdigest() != spec["sha256"]:
        raise ValueError(f'{spec["schema"]}: SHA-256 differs from cases.json')
    if [(c["id"], c["length"]) for c in spec["cases"]] != BOUNDARIES:
        raise ValueError("cases.json: expected below/2047, at/2048, above/2049")

    batch = []
    for case in spec["cases"]:
        prefix = spec["prefix"]
        loc = prefix + spec["pad"] * (case["length"] - len(prefix))
        xml = spec["before"] + loc + spec["after"]
        if not xml.isascii() or len(loc) != case["length"]:
            raise ValueError(f'{case["id"]}: invalid ASCII construction')
        batch.append({"id": case["id"], "xml": xml})
    return batch


def unique_fields(pairs):
    row = {}
    for key, value in pairs:
        if key in row:
            raise ValueError(f"duplicate JSON field {key}")
        row[key] = value
    return row


def compare(cases, results):
    if not isinstance(results, list):
        raise ValueError("expected an array of results")
    for index, case in enumerate(cases):
        label = f'result {index + 1} ({case["id"]})'
        if index >= len(results):
            raise ValueError(f"{label}: missing result")
        row = results[index]
        if not isinstance(row, dict):
            raise ValueError(f"{label}: expected an object")
        for field in ("id", "schema", "protocol"):
            if field not in row:
                raise ValueError(f"{label}.{field}: missing field")
            if row[field] != case[field]:
                raise ValueError(
                    f"{label}.{field}: expected {case[field]!r}, got {row[field]!r}"
                )
        for field in row.keys() - {"id", "schema", "protocol"}:
            raise ValueError(f"{label}.{field}: unexpected field")
    if len(results) > len(cases):
        raise ValueError(f"result {len(cases) + 1}: unexpected result")


def main(command):
    if not command:
        raise ValueError("usage: verify.py ADAPTER [ARG ...]")
    spec = json.loads((HERE / "cases.json").read_text(encoding="utf-8"))
    payload = json.dumps(inputs(spec)).encode("ascii")
    run = subprocess.run(command, cwd=ROOT, input=payload, stdout=subprocess.PIPE,
                         check=True)
    results = json.loads(run.stdout.decode("utf-8"), object_pairs_hook=unique_fields)
    compare(spec["cases"], results)
    print("PASS: 3 page loc cases (2047, 2048, 2049), schema and protocol")


if __name__ == "__main__":
    try:
        main(sys.argv[1:])
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        sys.exit(f"FAIL: {error}")
