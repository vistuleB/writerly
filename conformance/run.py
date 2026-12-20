"""Check a pinned corpus and send the exact sources and expected line kinds to a test adapter."""
import hashlib
import json
from pathlib import Path
import subprocess
import sys

root = Path(__file__).resolve().parent
manifest = (root / "cases.tsv").read_bytes()
digest = hashlib.sha256(manifest)
cases = {}
for row in manifest.decode().splitlines():
    name, expected = row.split("\t")
    data = (root / name).read_bytes()
    digest.update(hashlib.sha256(data).digest())
    if name in cases or name.startswith("invalid/") != (expected == "invalid"):
        sys.exit("Invalid manifest entry: " + name)
    kinds = None if expected == "invalid" else expected.split()
    if kinds is not None and len(kinds) != data.count(b"\n") + 1:
        sys.exit("Missing line classification: " + name)
    cases[name] = dict(source=data.decode(), kinds=kinds, path=str(root / name))
if set(cases) != {p.relative_to(root).as_posix() for p in root.rglob("*.wly")}:
    sys.exit("Manifest and corpus files differ")
if sys.argv[1:] == ["--digest"]:
    print(digest.hexdigest())
elif len(sys.argv) < 3:
    sys.exit("Usage: run.py PIN_FILE COMMAND [ARG ...]")
elif digest.hexdigest() != Path(sys.argv[1]).read_text().strip():
    sys.exit("Writerly corpus changed. Review the cases before updating " + sys.argv[1])
else:
    result = subprocess.run(sys.argv[2:], input=json.dumps(cases).encode())
    if result.returncode:
        sys.exit(result.returncode)
    print("Passed {} Writerly cases".format(len(cases)))
