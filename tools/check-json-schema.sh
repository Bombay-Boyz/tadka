#!/bin/sh
# Validate every JSON golden fixture against schema/diagnostic.schema.json.
# Needs python3 and the `jsonschema` package. Where the system Python refuses
# `pip install` (Debian, Ubuntu), use a virtual environment:
#   python3 -m venv /tmp/schema-venv && /tmp/schema-venv/bin/pip install jsonschema
#   PATH=/tmp/schema-venv/bin:$PATH sh tools/check-json-schema.sh
set -eu
cd "$(dirname "$0")/.."
python3 - <<'PY'
import glob, json, sys
from jsonschema import Draft202012Validator

schema = json.load(open("schema/diagnostic.schema.json"))
Draft202012Validator.check_schema(schema)
v = Draft202012Validator(schema)
bad = 0
files = sorted(glob.glob("test/golden/fixtures/json-*.txt"))
for f in files:
    errs = list(v.iter_errors(json.load(open(f))))
    for e in errs:
        print(f"{f}: {'/'.join(map(str, e.absolute_path))}: {e.message}")
    bad += len(errs)
print(f"checked {len(files)} fixtures against the schema: {'FAIL' if bad else 'ok'}")
sys.exit(1 if bad else 0)
PY
