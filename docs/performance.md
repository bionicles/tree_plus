# Performance Report (Rust Port)

Measured 2026-06-09 on Linux (WSL2), release build, default features.
Comparisons via hyperfine (warmup 1) against the legacy Python CLI
(Python 3.10, tree_plus 1.0.79). "Full" = components extracted; "concise"
= traversal + counting only.

## End-to-end CLI, this repository (473 files, ~50.7k lines, ~540k tokens)

| Invocation | Rust | Python | Speedup |
|---|---|---|---|
| `tree_plus -c .` (traversal+counting) | 11.8 ms ± 1.3 | 782.8 ms ± 3.5 | **66×** |
| `tree_plus .` (full extraction) | 28.0 ms ± 1.9 | 2.385 s ± 0.022 | **85×** |

Throughput at the full-extraction figure: ~17k files/s; ~75 MB/s of
repository text (2.1 MB of counted text; 7.5 MB on disk incl. binaries).

## Medium repositories (full extraction)

| Repository | Kind | Stats (Rust footer) | Rust wall | Speedup vs Python |
|---|---|---|---|---|
| Gymnasium | Python | 684 files, 63k lines, 704k tokens | ~20 ms | **84×** |
| diamond-types | Rust | 290 files, 75k lines, 1.27M tokens | ~40 ms | **70×** |
| ramda | JavaScript | 700 files, 46k lines, 389k tokens | ~30 ms | **55×** |

Reproduce with any local tree:

```
cargo build --release
hyperfine './target/release/tree_plus /path/to/repo > /dev/null' \
          'python tree_plus_cli.py /path/to/repo > /dev/null'
```

## Linux v6.15 C outlines

Tested on the Linux v6.15 tag at `0ff41df1cb26`. The previous executable
was the locally installed Tier 1 release build. Both builds scanned the same
checkout with warm caches and piped stdout to `wc -lc`. These are single
local runs including traversal, extraction, wrapping and output. The default
worker cap increased from 8 to 16 on this 28-thread machine.

| Mode | Wall seconds | Peak RSS MiB | Output lines |
|---|---:|---:|---:|
| Previous full tree | 30.43 | 1,329 | 7,930,474 |
| New full tree | 7.90 | 745 | 8,868,787 |
| New `--no-macros --names -n` | 5.84 | 430 | 2,651,798 |
| New `--stats` | 4.87 | 335 | 4 |

The new full tree includes more declarations. It omits spurious control
flow and adds prototypes and Linux syscall signatures. The renderer writes
rows directly to a buffered sink after traversal. It no longer allocates the
whole rendered string. Statistics mode can discard declarations after each
file. Plain text still retains labels until rendering, and JSON retains
full records. The existing one-million-token per-file cutoff still applies.

For the optional differential check, point `TREE_PLUS_KERNEL` at the
checkout. It compares function and syscall names and inclusive line ranges
in the `kernel/` subtree using the C grammar with and without preprocessing.

```sh
L="$HOME/hax/externals/linux"
TREE_PLUS_KERNEL="$L" cargo test -p tree_plus_core --lib kernel_comparison -- --ignored --nocapture
cargo build --release --locked --bin tprs
/usr/bin/time -f '%e %M' target/release/tprs "$L" | wc -lc
/usr/bin/time -f '%e %M' target/release/tprs --no-macros --names -n "$L" | wc -lc
/usr/bin/time -f '%e %M' target/release/tprs --stats "$L"
```

Across 566 files, every clean full parse matched. The full parser identified
18,052 records overall. On files where it recovered from syntax errors, 25
records appeared only in the full parse and 176 only in the optimized one.
A corrected range counts in both directions. For example, the full parser
ended `attach_global_ctx_data` at an inner brace on line 5270 of
`kernel/events/core.c`. The optimized range reaches the outer closing
brace at 5284. Both paths use Tree-sitter, so agreement cannot establish
compiler-level coverage. Linux macros and conditional compilation can
still obscure declarations.

## Historical Linux kernel run (torvalds/linux @ ~6.15, 101,136 files, 44.77M lines)

Single runs (`/usr/bin/time -v`), page cache warm:

| Invocation | Rust wall | Peak RSS | Notes |
|---|---|---|---|
| `tprs -c linux` | 0.50 s | 178 MB | 6,285 folders, 101,136 files, 44.77M lines, 409.2M tokens |
| `tprs linux` | 12.4 s | 1.5 GB | full extraction; 8.42M-line render (598 MB of output) |
| `tprs linux/kernel` | 0.23 s | — | 711 files, 553,855 lines; Python: 12.6 s → **~56×** |

The legacy Python CLI on the full tree: **10 min 2 s, 6.7 GB RSS** — and
its render timed out internally, so it printed only the stats footer,
while the Rust run includes the full 8.42M-line render. End-to-end that
is **~48×** faster with ~4.5× less memory.

Counts agree byte-for-byte with the legacy CLI on `linux/kernel`. On the
full tree they drift by 0.0005% (Python +208 lines, Rust +6,373 tokens of
409M) from a handful of invalid-UTF-8 kernel fixtures, consistent with
the documented decoding differences. Peak RSS on the Rust run is
dominated by the final render string (~600 MB) plus the assembled tree,
not by extraction.

The kernel run also surfaced two stack-overflow bugs, both fixed:

1. Extractor visitors recursed on AST depth.
   `arch/x86/kernel/cpu/microcode/intel-ucode-defs.h` is a headerless
   initializer-list fragment that tree-sitter parses as a deeply nested
   ERROR tree; the recursive walk blew rayon's 2 MiB worker stacks. All
   tree-sitter extractors now traverse with explicit heap stacks
   (regression test: `deep_nesting_never_overflows_worker_stacks`).
2. Rayon work-stealing nests `from_folder` frames on a worker while it
   waits in `join`, leaving too little headroom for tree-sitter's C
   frames on big trees (`drivers/` segfaulted). Extraction now runs in a
   dedicated pool with 16 MiB worker stacks.

Also reproducible via
`TREE_PLUS_BENCH_PATH=/path/to/linux cargo bench -p tree_plus_core`.

## Single-file extraction latency (criterion, mean)

| Fixture | Extractor | Mean |
|---|---|---|
| class_method_type.py (101 lines) | tree-sitter Python | 217 µs |
| test.ts (165 lines) | tree-sitter TypeScript | 386 µs |
| rust_test.rs (~190 lines) | tree-sitter Rust | 670 µs |
| catastrophic.c (754 lines, pathological) | tree-sitter C | 1.81 ms |

Criterion reports p50≈mean here with tight bounds (±1%); the pathological
C file that motivated the rewrite extracts in under 2 ms (the legacy regex
needed a timeout guard for files like it).

Run: `cargo bench -p tree_plus_core` (whole-repo benches accept
`TREE_PLUS_BENCH_PATH`).

## Where the time goes / tuning applied

- Files are processed in parallel with rayon after a deterministic sort, so
  output order never depends on scheduling; no locks in the hot path.
- One tree-sitter parser per thread (`thread_local`), grammars shared.
- All regexes compiled once (`LazyLock`); only the linear-time `regex`
  crate is used (no backtracking engine anywhere).
- Binary sniffing is capped at 1 KiB; CSV/JSONL read only the first lines;
  files over 1M tokens skip extraction (legacy behavior).
- Peak memory (full run on this repo): 43 MB RSS (`/usr/bin/time -v`),
  dominated by per-file contents held during parallel extraction.

## Measuring GitHub Actions

Use [the Rust workflow](../.github/workflows/rust.yml) to tune CI. Keep the
`Rust required` name stable because branch protection looks for that check.
The workflow runs on every PR to main. The scope job compares the proposed
merge to its first parent. Add new compiler inputs and fixture directories
to that comparison. Changes to dependencies and build configuration should
also refresh the shared cache via the main push paths.

Rust changes run tests on Linux, macOS and Windows in parallel. Linux runs
formatting and Clippy. The CI environment disables incremental compilation
and debug info without changing developer profiles. Dependency caches are
separate per OS. To refresh them after a toolchain change, manually run the
Rust workflow on main. Python jobs run on relevant PRs and remain advisory.

Compare a cold run with a warm one before changing the matrix. Inspect
checkout, cache restore and save times alongside compilation and tests.
The sum of job durations measures runner use. The interval from PR update
to the required check finishing includes queueing and determines merge delay.

```sh
gh run list --workflow rust.yml --limit 10
gh run view "$RUN_ID" --json jobs --jq '.jobs[] | .name, (.steps[] | [.name, .startedAt, .completedAt] | @tsv)'
gh api "repos/{owner}/{repo}/actions/runs/$RUN_ID/jobs?per_page=100" \
  --jq '[.jobs[] | select(.conclusion == "success") | (.completed_at | fromdateiso8601) - (.started_at | fromdateiso8601)] | add'
```

On PR #37, the three Rust jobs used 125 runner-seconds on the final PR
revision and another 153 on the main push. The full legacy Python matrix
used 1,412 and 1,584 respectively. These are observed durations, excluding
queueing. An ordinary Rust source change now avoids both Python matrices
and the duplicate main run. A change to shared fixtures can trigger both
languages on the PR.
