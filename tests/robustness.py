"""Seeded mutation smoke test across CLI routes. Run more rounds with a second argument."""
import json
import random
import sqlite3
import subprocess
import sys
import tempfile
from pathlib import Path

from check_language_coverage import probes


def populate(root, rounds):
    rng = random.Random(417)
    cases = list(probes()) + [
        (".ipynb", '{"cells":[{"cell_type":"code","source":["def probe(): pass"]}]}'),
        (".astro", "---\nfunction probe() {}\n---\n<h1>probe</h1>"),
        (".py", "@triton.jit\ndef probe(): pass"),
        (".yaml", "apiVersion: v1\nkind: Service\nmetadata:\n  name: probe"),
        ("Pulumi.yaml", "name: probe\nruntime: python"),
        (".tsx", "export const Probe = () => <div />"),
        (".lean", "namespace T\ntheorem probe : True := by trivial\nend T"),
        ("Chart.yaml", "name: probe\nversion: 1.0\napiVersion: v2"),
        ("requirements.txt", "probe[dev]>=1.0"),
        ("package.json", '{"name":"probe","scripts":{"check":"demo"}}'),
        (".json", '{"$schema":"example","properties":{"probe":{}}}'),
        (".json", '{"jsonrpc":"2.0","method":"probe","params":[]}'),
        ("Dockerfile.dev", "FROM alpine AS probe"),
        (".kts", "fun probe() {}"),
        (".mjs", "export const probe = () => 42"),
        (".bash", "probe() { echo ok; }"),
        (".gql", "type Probe { x: String }"),
        (".txt", "# TODO probe"),
        (".rs", "fn probe() { /* TODO: text */ }"),
    ]
    for i, (route, source, *_) in enumerate(cases):
        for j in range(rounds):
            folder = root / f"case{i}-{j}"
            folder.mkdir()
            path = folder / ("probe" + route if route.startswith(".") else route)
            if source is None:
                with sqlite3.connect(path) as db:
                    db.execute(f'CREATE TABLE "probe {j}"(x int)')
                db.close()
                if j % 2:
                    path.write_bytes(path.read_bytes()[:200])
                continue
            offset = rng.randrange(len(source) + 1)
            insert = "".join(rng.choices("é\t🔥漢a?{}[]\n#/'\"$<>:*\\", k=rng.randrange(1, 120)))
            text = (source[:offset] if j == 0 else
                    source[:offset] + insert + source[offset:] if j % 2 else
                    insert + "\n" + source + "\n" + insert[::-1])
            path.write_text(text, encoding="utf8")
    return len(cases) * rounds


def main(binary, rounds):
    with tempfile.TemporaryDirectory() as tmp:
        expected = populate(Path(tmp), rounds)
        data = subprocess.check_output([binary, "--json", "-o", tmp], timeout=120)
        stack = [json.loads(data)["tree"]]
        count = 0
        while stack:
            node = stack.pop()
            stack.extend(node["subtrees"])
            if node.get("path"):
                count += 1
            for i, d in enumerate((node.get("outline") or {}).get("declarations", [])):
                assert 0 < d["start_line"] <= d["end_line"], d
                assert d.get("parent") is None or 0 <= d["parent"] < i, d
        assert count == expected, (count, expected)
        print(f"Checked {count} mutated files")


if __name__ == "__main__":
    main(sys.argv[1], int(sys.argv[2]) if len(sys.argv) > 2 else 6)
