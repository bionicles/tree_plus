"""Compare manually labeled open-source excerpts with the CLI's declaration names."""
import argparse
from collections import Counter
import csv
import hashlib
import json
from pathlib import Path
import subprocess
import tempfile
import urllib.request


def sample(row, cache, fetch):
    path = cache / row["sha256"]
    if path.exists():
        data = path.read_bytes()
    elif fetch:
        url = row["url"]
        if not url.startswith("https://raw.githubusercontent.com/"):
            raise ValueError(url)
        with urllib.request.urlopen(url, timeout=30) as response:
            data = response.read(16 * 1024 * 1024)
        first, last = int(row["first"]), int(row["last"])
        if first:
            data = b"\n".join(data.splitlines()[first - 1:last]) + b"\n"
    else:
        raise FileNotFoundError(f"{path} missing. Pass --fetch to populate the cache.")
    if hashlib.sha256(data).hexdigest() != row["sha256"]:
        raise ValueError(f"Source changed, review {row['url']}")
    if not path.exists():
        path.write_bytes(data)
    return data


def run(binary, root, rows):
    output = subprocess.check_output([binary, "--json", "-o", root], timeout=120)
    result = {}
    for folder in json.loads(output)["tree"]["subtrees"]:
        item, = folder["subtrees"]
        names = [d["name"] for d in (item.get("outline") or {}).get("declarations", [])]
        names.extend(s[:-7] for s in item["components"] if s.endswith(" table:"))
        result[int(folder["name"])] = Counter(names)
    print("language\tmatched\tmissed\textra\tmissing names\textra names")
    totals = Counter()
    for i, row in enumerate(rows):
        actual = result[i]
        wanted = Counter([] if row["expected"] == "-" else row["expected"].split("|"))
        misses = wanted - actual
        extras = actual - wanted
        hits = sum((wanted & actual).values())
        totals.update(matched=hits, missed=sum(misses.values()), extra=sum(extras.values()))
        print(row["language"], hits, sum(misses.values()), sum(extras.values()),
              "|".join(misses.elements()), "|".join(extras.elements()), sep="\t")
    print("total", totals["matched"], totals["missed"], totals["extra"], sep="\t")
    return totals


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary")
    parser.add_argument("cache", type=Path)
    parser.add_argument("--fetch", action="store_true")
    parser.add_argument("--check", action="store_true", help="Fail on any missing or extra name")
    options = parser.parse_args()
    options.cache.mkdir(parents=True, exist_ok=True)
    with Path(__file__).with_suffix(".tsv").open(encoding="utf8") as manifest:
        cases = list(csv.DictReader(manifest, delimiter="\t"))
    with tempfile.TemporaryDirectory() as tmp:
        for index, case in enumerate(cases):
            directory = Path(tmp) / str(index)
            directory.mkdir()
            (directory / case["filename"]).write_bytes(sample(case, options.cache, options.fetch))
        totals = run(options.binary, tmp, cases)
        if options.check and (totals["missed"] or totals["extra"]):
            raise SystemExit(1)
