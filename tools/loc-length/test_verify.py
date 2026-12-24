"""Exercise the actual CLI and stdin/stdout contract using Python alone."""

import json
from pathlib import Path
import subprocess
import sys
import unittest


HERE = Path(__file__).resolve().parent


def adapter(mode):
    # Independent byte check, including the absence of answers in the request.
    start = ('<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'
             '<url><loc>https://example.com/')
    end = "</loc></url></urlset>"
    inputs = [
        {"id": name, "xml": start + "a" * count + end}
        for name, count in [("below", 2027), ("at", 2028), ("above", 2029)]
    ]
    if json.load(sys.stdin) != inputs:
        sys.exit("wrong inputs")

    warning = {"code": "PROTOCOL_URL_TOO_LONG", "severity": "warning"}
    schema = {"code": "SCHEMA_INVALID", "severity": "warning"}
    rows = [
        {"id": "below", "schema": [], "protocol": []},
        {"id": "at", "schema": [], "protocol": [warning]},
        {"id": "above", "schema": [schema], "protocol": [warning]},
    ]
    if mode == "protocol-off-by-one":
        rows[1]["protocol"] = []
    elif mode == "schema-off-by-one":
        rows[1]["schema"] = [error]
    elif mode == "empty":
        rows = []
    elif mode == "missing":
        rows.pop()
    elif mode == "duplicate":
        rows[1] = rows[0]
    elif mode == "reordered":
        rows.reverse()
    elif mode == "extra":
        rows.append(dict(rows[0], id="extra"))
    elif mode == "missing-field":
        del rows[0]["protocol"]
    elif mode == "first-difference":
        rows[1]["schema"] = [error]
        rows[1]["protocol"] = []
    elif mode == "silent":
        return
    elif mode == "failed":
        print(json.dumps(rows))
        sys.exit(1)
    print(json.dumps(rows))


def verify(mode):
    return subprocess.run(
        [sys.executable, str(HERE / "verify.py"), sys.executable,
         str(HERE / "test_verify.py"), "adapter", mode],
        capture_output=True, text=True, timeout=15,
    )


class VerifierTest(unittest.TestCase):
    def test_correct(self):
        run = verify("correct")
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertIn("PASS: 3 page loc cases", run.stdout)

    def test_mutations(self):
        for mode, diagnostic in [
            ("protocol-off-by-one", "result 2 (at).protocol"),
            ("schema-off-by-one", "result 2 (at).schema"),
            ("empty", "result 1 (below): missing result"),
            ("missing", "result 3 (above): missing result"),
            ("duplicate", "result 2 (at).id"),
            ("reordered", "result 1 (below).id"),
            ("extra", "result 4: unexpected result"),
            ("missing-field", "result 1 (below).protocol: missing field"),
            ("first-difference", "result 2 (at).schema"),
            ("silent", "Expecting value"),
            ("failed", "non-zero exit status"),
        ]:
            with self.subTest(mode=mode):
                run = verify(mode)
                self.assertNotEqual(run.returncode, 0)
                self.assertIn(diagnostic, run.stderr)
                self.assertNotIn("PASS", run.stdout)
                print(f"Rejected {mode}: {diagnostic}")


if __name__ == "__main__":
    if sys.argv[1:2] == ["adapter"]:
        adapter(sys.argv[2])
    else:
        unittest.main()
