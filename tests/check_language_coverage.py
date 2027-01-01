"""Compare Python dispatch with real tprs output. Requires only the standard library."""

import ast
import csv
import json
from pathlib import Path
import sqlite3
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]


def python_routes():
    module = ast.parse((ROOT / "tree_plus_src/parse_file.py").read_text(encoding="utf8"))
    routes = set()
    for node in module.body:
        if isinstance(node, ast.Assign) and any(
            isinstance(t, ast.Name) and t.id.endswith("_EXTENSIONS") for t in node.targets
        ):
            routes.update(ast.literal_eval(node.value))
        if isinstance(node, ast.FunctionDef) and node.name == "parse_file":
            for child in ast.walk(node):
                if isinstance(child, ast.Constant) and isinstance(child.value, str):
                    if child.value.startswith(".") or child.value in {
                        "Makefile", "Justfile", "Cargo.toml", "pyproject.toml"
                    }:
                        routes.add(child.value)
    return {route.lower() for route in routes}


# Existing dispatch paths. Each sample must produce a symbol containing Probe.
SAMPLES = {
    ".c .h .cc .cpp .cu .cuh .hpp": "int Probe(void) { return 0; }",
    ".js .jsx .ts .tsx": "export function Probe() {}",
    ".d.ts": "export declare function Probe(): void;",
    ".py .pyi": "def Probe(): ...",
    ".rs": "pub fn Probe() {}",
    ".sh": "Probe() { true; }",
    ".go": "package demo\nfunc Probe() {}",
    ".java": "class Probe {}",
    ".kt": "class Probe",
    ".swift": "struct Probe {}",
    ".lean": "def Probe : Nat := 1",
    ".md .mdx .mdc .markdown": "# Probe",
    ".rst": "Probe\n=====",
    ".txt": "- [ ] Probe",
    ".sql": "CREATE TABLE Probe (id int);",
    ".proto": "message Probe {",
    ".graphql": "type Probe {",
    ".env": "PROBE=1",
    ".csv": "Probe,value\n1,2\n3,4",
    ".jsonl": '{"Probe":1}\n{"Probe":2}',
    ".json": '{"Probe":1}',
    ".yaml .yml": "Probe: 1",
    ".db .sqlite": None,
    "Cargo.toml pyproject.toml": "[Probe]\nx = 1",
    "Makefile Justfile": "Probe:",
}


def probes():
    for group, source in SAMPLES.items():
        for route in group.split():
            yield route, source, "Probe", None
    with (ROOT / "docs/language-gaps.tsv").open(encoding="utf8") as f:
        for row in csv.DictReader(f, delimiter="\t"):
            for ext in row["extensions"].split():
                yield "." + ext, row["source"], row["name"], row["language"]


def main(binary):
    expected = python_routes()
    verified = set()
    errors = []
    with tempfile.TemporaryDirectory() as tmp:
        for route, source, name, language in probes():
            path = Path(tmp) / ("sample" + route if route.startswith(".") else route)
            if source is None:
                db = sqlite3.connect(path)
                db.execute("CREATE TABLE Probe(id INTEGER)")
                db.close()
            else:
                path.write_text(source + "\n", encoding="utf8")
            tree = json.loads(subprocess.check_output([binary, "--json", "-o", path]))["tree"]
            outline = tree.get("outline") or {}
            symbols = [d["name"] for d in outline.get("declarations", [])]
            symbols.extend(tree["components"])
            if (language and outline.get("language") != language) or not any(
                name.casefold() in symbol.casefold() for symbol in symbols
            ):
                errors.append(f"{route} expected {language or ''} {name}, got {symbols}")
            else:
                verified.add(route.lower())
    missing = sorted(expected - verified)
    print(f"{len(expected & verified)}/{len(expected)} Python routes, "
          f"{len(verified - expected)} extra routes verified")
    if missing or errors:
        sys.exit("\n".join([f"Missing routes {missing}", *errors]))


if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else ROOT / "target/debug/tprs")
