"""Shared Lean 4.36 fixtures are also checked by Rust golden_parity."""

import json
from pathlib import Path

import pytest
from click.testing import CliRunner

from tree_plus_cli import main
from tree_plus_src import from_seed, parse_file
from tree_plus_src.parse_file import parse_lean


@pytest.mark.parametrize("name", ["DriftCore", "Outline"])
def test_lean_components(name):
    path = Path("tests/lean") / (name + ".lean")
    expected = json.loads(path.with_suffix(".json").read_text(encoding="utf8"))
    assert parse_file(path) == expected


def test_lean_cli(monkeypatch):
    monkeypatch.delenv("DEBUG_TREE_PLUS", raising=False)
    monkeypatch.setenv("COLUMNS", "60")
    runner = CliRunner()
    args = ["-g", "*.lean", "tests/lean"]
    full = runner.invoke(main, args)
    assert full.exit_code == 0
    assert "@[simp] theorem Tree.left_cons" in full.output
    assert "([v] : List Nat).length = 1" in full.output
    assert "xorVec x (xorVec y z)" in full.output
    assert "funext" not in full.output
    compact = runner.invoke(main, ["--lean-names"] + args)
    assert compact.exit_code == 0
    assert "theorem xorVec_assoc" in compact.output
    assert "theorem xorVec_assoc {" not in compact.output
    assert "def «quoted := name»" in compact.output
    assert "example (x : α) : x = x" in compact.output
    assert "instance : Pointed Nat" in compact.output
    assert "TODO: check bounds" in compact.output


def test_lean_project(tmp_path):
    (tmp_path / ".lake").mkdir()
    (tmp_path / ".lake/Library.lean").write_text("def dependency := 1")
    (tmp_path / "α.lean").write_text("def alpha := 0")
    (tmp_path / "β.lean").write_text("def beta := 2")
    tree = from_seed(str(tmp_path))
    assert tree.n_files == 2
    assert "def alpha" in tree.into_str()
    assert "def beta" in tree.into_str()


def test_large_lean_proof():
    proof = "  have localFact : True := by trivial\n" * 20000
    source = (
        "theorem first : True := by\n"
        + proof
        + "  trivial\ntheorem last : True := by trivial"
    )
    assert parse_lean(source) == ["theorem first : True", "theorem last : True"]
