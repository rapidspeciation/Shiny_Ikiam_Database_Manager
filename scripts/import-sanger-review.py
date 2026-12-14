"""Convert the private Sanger review CSV to an untracked server snapshot."""
import argparse
import csv
import json
from pathlib import Path
from tempfile import NamedTemporaryFile

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("source", type=Path)
parser.add_argument("target", type=Path)
parser.add_argument("--sex-enrichment", type=Path,
                    help="JSON keyed by CAM with db, ocr, ocrText, model and modelProb (0–1)")
args = parser.parse_args()
source, target = args.source, args.target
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
enriched = 0
if args.sex_enrichment:
    enrichment = json.loads(args.sex_enrichment.read_text(encoding="utf-8-sig"))
    if not isinstance(enrichment, dict):
        raise ValueError("Expected a JSON object keyed by CAM")
    for row in rows:
        sex = enrichment.get(row["cam"])
        if sex is None:
            continue
        if not isinstance(sex, dict):
            raise ValueError(f"Invalid sex data for {row['cam']}")
        prob = sex.get("modelProb")
        valid = (None, "male", "female")
        if (sex.get("db") not in valid or sex.get("model") not in valid
                or sex.get("ocr") not in (*valid, "none", "unclear")
                or (sex.get("ocrText") is not None and not isinstance(sex["ocrText"], str))
                or (prob is not None and (type(prob) not in (float, int) or not 0 <= prob <= 1))):
            raise ValueError(f"Invalid sex data for {row['cam']}")
        if row["field"] == "sex":
            for key, column in (("db", "recorded"), ("model", "predicted")):
                if sex.get(key) is not None and sex[key] != row[column]:
                    parser.error(f"{row['cam']}: {key} disagrees with {column} sex")
        fields = ("db", "ocr", "ocrText", "model", "modelProb")
        if any(key in sex for key in fields):
            row["sex"] = {key: sex[key] for key in fields if key in sex}
            enriched += 1
    if not enriched:
        parser.error("No candidates matched the sex enrichment file")

# Create privately in the destination directory so replacement is atomic.
tmp = NamedTemporaryFile("w", encoding="utf-8", dir=target.parent, delete=False)
temp_path = Path(tmp.name)
try:
    with tmp:
        json.dump(rows, tmp, ensure_ascii=False)
        tmp.write("\n")
    temp_path.replace(target)
finally:
    temp_path.unlink(missing_ok=True)
print(f"Imported {len(rows)} candidates, {enriched} with sex enrichment")
