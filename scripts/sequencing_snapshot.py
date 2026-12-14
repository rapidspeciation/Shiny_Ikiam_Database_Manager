"""Build the private, read-only tracker from a manifest audit and Sanger's public ToLQC reports.

python3 scripts/sequencing_snapshot.py AUDIT_DIRECTORY OUTPUT_DIRECTORY [--refresh]
The output directory must be private. Only sequencing.json is served by the app.
"""
import argparse
import csv
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timezone
import json
from pathlib import Path
import re
from urllib.request import urlopen

ROOT = "https://tolqc.cog.sanger.ac.uk/"
GROUP = "meier/insects"
PLATFORMS = {"pacbio": "PacBio", "illumina": "Illumina", "ont": "ONT"}


def save(path, data):
    tmp = path.with_suffix(".tmp")
    tmp.touch(mode=0o600)
    tmp.write_text(json.dumps(data, ensure_ascii=False, separators=(",", ":")), encoding="utf-8")
    tmp.replace(path)


def report(slug):
    """Extract only specimen identifiers, tissue evidence and positive yields. Never execute remote scripts."""
    if not re.fullmatch(r"[A-Za-z0-9_-]+", slug):
        raise ValueError("Unexpected report name")
    samples, runs, seen = [], [], set()
    with urlopen(f"{ROOT}{GROUP}/{slug}/", timeout=30) as response:
        for raw in response:
            match = re.match(rb"\s*var (sts|pacbio|illumina|ont)\s*=\s*(\[.*)", raw)
            if not match:
                continue
            table = match[1].decode()
            seen.add(table)
            for item in json.JSONDecoder().raw_decode(match[2].decode())[0]:
                if table == "sts":
                    if item.get("public_name"):
                        samples.append([item["public_name"], item.get("organism_part"), item.get("tube_id")])
                    continue
                yield_field = "total_length" if table == "illumina" else "sum"
                bases = int(item.get(yield_field) or 0)
                if bases > 0 and item.get("specimen"):
                    runs.append([item["specimen"], PLATFORMS[table], bases, item.get("date")])
    # Some older reports predate the ONT section.
    if not {"sts", "illumina", "pacbio"} <= seen:
        raise ValueError(f"Missing report tables: {seen}")
    return {"samples": samples, "runs": runs}


def fetch(path, refresh):
    if path.exists() and not refresh:
        cache = json.loads(path.read_text())
    else:
        with urlopen(ROOT + "data.json", timeout=30) as response:
            entries = [r for r in json.load(response) if r["group"] == GROUP]
        if not entries:
            raise ValueError("No Meier species listed")
        cache = {"date": datetime.now(timezone.utc).date().isoformat(), "reports": {
            r["_name"]: {"name": r["name"], "labels": [v for v in r["specimens"].split(",") if v.strip()]}
            for r in entries}}
    reports = cache["reports"]
    todo = [slug for slug in reports if "runs" not in reports[slug]]
    with ThreadPoolExecutor(max_workers=3) as pool:
        jobs = {slug: pool.submit(report, slug) for slug in todo}
        for n, (slug, job) in enumerate(jobs.items(), 1):
            try:
                reports[slug].update(job.result())
            except (OSError, ValueError, TypeError) as exc:
                print(slug, str(exc)[:100], flush=True)
            if n % 20 == 0:
                print(n, "of", len(todo), flush=True)
                save(path, cache)
    save(path, cache)
    return cache


def clean(value):
    return value.strip().upper()


def snapshot(directory, cache):
    """Join by exact case-insensitive label only. The audit tests collection membership for manifest IDs."""
    keys = json.loads((directory / "keycheck.json").read_text())
    collection = {clean(v) for v in keys["collection"]}
    manifest = {clean(v) for v in keys["manifest"]}
    records = {}

    def row(label):
        key = clean(label)
        if key not in records:
            records[key] = dict(id=label.strip(), names=[], reports=[], tissues=[], runs=[],
                                submitted=key in manifest,
                                collection="matched" if key in collection else "missing" if key in manifest else "unknown")
        return records[key]

    for label in keys["manifest"]:
        row(label)

    with (directory / "manifest-review.csv").open(encoding="utf-8-sig", newline="") as source:
        reviewed = set()
        for item in csv.DictReader(source):
            label = item["ToLID"]
            reviewed.add(clean(label))
            r = row(label)
            r["countries"] = item["Countries"]
            r["names"] = item["Manifest names"].split(" / ")
            r["ithomiini"] = item["Genus in Ithomiini reference"] == "Yes"
            fields = item["Other matching fields"]
            r["links"] = [] if fields == "None" else fields.split(", ")
    if reviewed != manifest - collection:
        raise ValueError("Manifest review and key check disagree. Supply extracts from the same snapshot.")

    reports = cache["reports"]
    for slug, report_data in reports.items():
        def add(label):
            r = row(label)
            if report_data["name"] not in r["names"]:
                r["names"].append(report_data["name"])
            if "runs" in report_data and slug not in r["reports"]:
                r["reports"].append(slug)
            return r

        for label in report_data["labels"]:
            add(label)
        for label, part, tube in report_data.get("samples", []):
            r = add(label)
            if part and tube and part not in ("NOT_PROVIDED", "UNKNOWN", "NA") and [part, tube] not in r["tissues"]:
                r["tissues"].append([part, tube])
        for label, platform, bases, date in report_data.get("runs", []):
            if bases > 0:
                add(label)["runs"].append([platform, bases, date])

    # Older platform extracts can contain a label absent from the current species reports.
    # Use them only for missing yield evidence, never sum the two sources.
    current = {key for key, r in records.items() if r["runs"]}
    for platform, runs in json.loads((directory / "meier-runs.json").read_text()).items():
        if platform not in PLATFORMS.values():
            continue
        for label, name, date, bases, _status in runs:
            if clean(label) in current or bases <= 0:
                continue
            r = row(label)
            if name not in r["names"]:
                r["names"].append(name)
            r["archived"] = True
            r["runs"].append([platform, bases, date])

    return {"mirror": keys["timestamp"], "fetched": cache["date"], "species": len(reports),
            "unavailable": [v["name"] for v in reports.values() if "runs" not in v],
            "rows": sorted(records.values(), key=lambda r: (not r["runs"], r["names"] or ["~"], r["id"]))}


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("audit", type=Path)
    parser.add_argument("out", type=Path)
    parser.add_argument("--refresh", action="store_true")
    args = parser.parse_args()
    args.out.mkdir(exist_ok=True, parents=True, mode=0o700)
    data = fetch(args.out / "meier.json", args.refresh)
    save(args.out / "sequencing.json", snapshot(args.audit, data))
