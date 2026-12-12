# tree_plus Rust Port — Architecture

## Layout

```
crates/tree_plus_core      # library
  src/model.rs             # TreePlus, Category, counts
  src/config.rs            # TreePlusConfig (CLI flags map here)
  src/walk.rs              # traversal + tree construction (legacy engine.py)
  src/ignore.rs            # fnmatch-compatible ignore + amortized globs
  src/sort.rs              # natural path sort (natsort.os_sorted parity)
  src/count.rs             # wc-style token/line counting
  src/render.rs            # rich-Tree-compatible deterministic renderer
  src/extract/mod.rs       # dispatch (the legacy parse_file, renamed)
  src/extract/outline.rs   # declaration records, filtering and text labels
  src/extract/lean.rs      # Lean command and signature scanner
  src/extract/markers.rs   # TODO/BUG/NOTE markers
  src/extract/markdown.rs  # Markdown, RST, txt checkboxes
  src/extract/simple.rs    # .env, requirements, Makefile, Angular helpers
  src/extract/data.rs      # JSON family, JSONL, YAML, TOML, CSV, SQLite
  src/extract/treesitter/  # Rust, Python, JS/TS, shell, Go, Java, Kotlin, Swift, C/C++
  tests/golden_parity.rs   # byte-level parity vs legacy Python goldens
  benches/tree_plus_bench.rs
crates/tree_plus_cli       # clap binaries `tprs` and `tree_plus`
tests/golden/              # golden generator + legacy goldens
```

## Naming correction

The legacy `parse_file` name was misleading: it never parsed files
generically; it extracted displayable component labels. The Rust analog is
`extract::extract_components(path, syntax)`.

## Why Tree-sitter for the major languages

Rust, Python, JavaScript, TypeScript, shell, Go, Java, Kotlin and Swift share an iterative syntax
walk in `treesitter/declarations.rs`. Each worker reuses its parser.
Language handlers can emit several siblings from a single syntax node,
including grouped field names and enum cases. The walker records parent indices in source order. Lean creates
the same records directly, using the proof boundary for the signature and
the full command for the range. C uses a separate iterative visitor over a reduced translation unit.
Function bodies and initializer interiors are blanked with byte offsets
and line breaks preserved. Unbalanced braces fall back to the full source.
Simple register headers use a restricted directive scanner. The CLI uses a separate
iterative C++ walker that tracks access sections, templates and owners.
The original label extractor remains available for library compatibility.

The flat declaration list keeps deeply nested inputs safe to traverse and
serialize. Visibility and trust filters remap parent indices before rendering.
The CLI can serialize the records or aggregate statistics without rendering
the text tree. Counts and parsing share file bytes for counted files.

## Why regex stays for the simple extractors

Markers, Markdown/RST headings, .env, requirements.txt, Makefile targets and
similar line-oriented formats are matched with the `regex` crate, compiled
once via `std::sync::LazyLock`. These patterns are anchored, bounded, and
have no look-around, so the linear-time `regex` engine is sufficient and
safe (no catastrophic backtracking by construction).

## Why fancy-regex is not used

An early draft ported the legacy TypeScript/C regexes verbatim with
fancy-regex (the originals need look-around). It was removed in favor of
tree-sitter formatters: backtracking regexes in the hot path are exactly the
failure mode the rewrite exists to remove (see `catastrophic.c`, a fixture
that exists because the legacy regex approach nearly exploded on it).

## Why nom/pest are not used

No mainstream language gets a homegrown grammar. Tree-sitter covers the big
languages; everything else in scope is line-oriented (regex) or structured
data with a native parser (serde_json, toml, serde_yaml, rusqlite).

## Source maps and agent queries

The CLI enables `TreePlusConfig.source_map`. This adds C++ and manifest
syntax trees and located line scans for other formats. The library defaults
preserve historical label snapshots. The CLI and library share the
declaration model. A reverse pass marks all ancestors of query hits. A
forward pass remaps their indices before rendering and counting.

The optional disk cache keys parsed outlines by BLAKE3 of source bytes,
file name, build identity and extraction options. Visibility and query
filters run after retrieval. Local dependency targets are resolved afresh.
Reads validate parent indices and ranges. Writers publish complete entries
by rename. Cache files contain signatures and must use a trusted directory.

Git selection uses NUL-delimited status records and a set of existing files
and ancestor directories to prune traversal. The agent renderer skips the
human footer, counts path and newline costs against the output budget and
writes diagnostics separately. A budget bounds output size. Traversal and
parsing still complete before rendering.

## Data and config parsers

The source map uses Tree-sitter for JSON objects, YAML and TOML. The
compatibility extractors use the following libraries.

- JSON / package.json / JSON-RPC / OpenRPC / JSON Schema: `serde_json`
  (with `preserve_order` so output order matches the file).
- TOML (Cargo.toml, pyproject.toml): `toml` (with `preserve_order`).
- YAML (k8s, Ansible, GitHub workflows, OpenAPI): `serde_yaml` multi-doc.
- SQLite (.db/.sqlite): `rusqlite` behind the default-on `sqlite` feature.
- CSV: header line split, mirroring the legacy first-3-lines behavior
  (the csv crate would change behavior; the legacy reads only the header).

## Traversal, determinism, parallelism

- `walk.rs` recursion mirrors the legacy `Path.iterdir()` walk; entries are
  sorted with `sort::os_sort_key` before any parallel work, then files are
  processed with rayon (`into_par_iter`) and collected in order, so output
  is deterministic regardless of thread scheduling.
- Ignores apply below each seed. Glob filters track matches and their
  ancestors. Directory symlinks are skipped during descent.
- Binary detection reads at most 1 KiB; counting skips the legacy extension
  list; files above 1M tokens skip extraction.

## Rendering

Text output uses `render_to` with a buffered writer. Traversal finishes
before rendering to preserve sorted trees and directory counts. Text mode
releases per-file declaration records once it has formatted the labels.
Statistics mode aggregates per-file counts before discarding declarations.
JSON keeps structured declarations. Library callers can request both
representations and use `render_to_string` when a string is required.

`render.rs` reimplements the small slice of `rich` the legacy output
depends on: tree guides, multiline label continuation, cell-width-aware
word wrapping (`divide_line`/`chop_cells` ports, fold semantics), 8-cell tab
expansion, and trailing-space removal. Width is 80 when piped (the legacy
capture width), the terminal width when interactive, and 128 under
`TREE_PLUS_UPDATE_README=YES`.

## How to add a new language

1. Route the extension in `extract/treesitter/declarations.rs` for a new
   grammar or `extract/mod.rs` for another source format.
2. Extract names, visibility, trust markers and signature boundaries from
   syntax. Keep the complete item range, including its body.
3. Pin a representative fixture, a misleading string or comment, a
   malformed input and a large input. Check CLI output and JSON separately.
4. Compare declaration identities and ranges with a compiler or another
   parser. Record discrepancies and coverage limits in the language plan.
