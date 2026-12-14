"""Convert the private Sanger review CSV to an untracked server snapshot."""
import csv
import json
from pathlib import Path
import sys

source, target = map(Path, sys.argv[1:])
with source.open(encoding="utf-8-sig", newline="") as f:
    rows = [
        dict(id=r["CAM"] + ":" + r["field"], cam=r["CAM"], species=r["species"],
             field=r["field"], recorded=r["historical_value"], predicted=r["model_hypothesis"],
             screen=r["screen"])
        for r in csv.DictReader(f)
    ]
if len({r["id"] for r in rows}) != len(rows) or not all(
    r["field"] in ("sex", "form/epithet") and all(r.values()) for r in rows
):
    raise ValueError("Invalid or duplicate review candidate")
target.write_text(json.dumps(rows, ensure_ascii=False) + "\n")
target.chmod(0o600)
