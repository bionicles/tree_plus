# Tier 1 validation for tprs

## Repeatable checks

Run from the workspace root.

```sh
cargo fmt --all -- --check
cargo clippy --locked --all-targets --all-features -- -D warnings
cargo test --locked --workspace --all-features
cargo check --locked -p tree_plus_core --no-default-features
cargo run --locked --release --bin tprs -- --names -n tests/tier1
cargo run --locked --release --bin tprs -- --public --json --stats tests/tier1 tests/lean
```

The [mixed source fixtures](../tests/tier1) are small, hand-written examples
of common syntax and failure cases. The CLI test checks their complete
[rendered outline](../tests/golden/tier1.txt), plus public filtering, ranges,
JSON links, stats, glob and folder inputs, concise mode and trust selection.
The [Lean fixtures](../tests/lean) include the pinned Drift examples.
The [Rust component expectations](../tests/golden/tier1.json) supplement
historical Python captures. Review changes against the original source.

## Local audit on 2026-12-12

The broader comparison used a local sample of up to 30 tracked files per
extension per checkout, each at most 150,000 bytes, excluding common build
and dependency directories. The Lean comparison used the previous 86-file
Drift snapshot and Lean 4.36 parser results. The local projects evolve
independently. These measurements are observations, not CI thresholds.

| Reference | Accepted files / sampled | Compared items | Misses | Extras |
|---|---:|---:|---:|---:|
| Rust syn functions and methods | 345 / 388 | 3,166 | 0 | 0 |
| CPython AST classes, sync and async definitions | 392 / 413 | 2,869 | 0 | 0 |
| TypeScript compiler on JS and JSX | 257 / 260 | 3,356 | 0 | 0 |
| TypeScript compiler on TS and TSX | 316 / 322 | 947 | 0 | 0 |
| Bash syntax check and independent function header scan | 218 / 218 | 332 | 0 | 0 |

The first four comparisons matched multisets of names and inclusive start
and end lines. The web comparison covered functions, bound arrows, classes,
methods, interfaces, types and enums. Bash used `bash -n` followed by a
separate scan for function names and start lines, including subshell bodies.
This is weaker evidence than a compiler range comparison.

On the 84 accepted Lean files, 8,880 selected command headers and ranges
matched and all 103 checked previews agreed. Two migrating files were excluded.
The Lean check used normalized whitespace and selected declaration kinds.
It did not test elaboration, macro expansion or transitive trust.

The comparisons exclude files rejected by the reference parsers. A clean
sample does not guarantee completeness on malformed inputs, framework
conventions, dynamic APIs, anonymous code or generated declarations.

## Local release measurements

Median wall seconds over three invocations per mode on Linux, using the
prior local Rust build and the new release build. Direct file seeds were
used except for the Drift directory. Peak resident memory is the maximum of
the three default runs. Sizes count UTF-8 tree output before the footer.

| Input | Previous seconds | New seconds | Peak MiB before / after | New output bytes | With `--names` |
|---|---:|---:|---:|---:|---:|
| Rust | 1.41 | 0.25 | 14 / 34 | 519,867 | 321,496 |
| Python | 3.29 | 0.81 | 15 / 29 | 306,751 | 192,823 |
| JS, JSX, TS, TSX | 1.00 | 0.21 | 20 / 42 | 405,203 | 324,132 |
| Shell | 0.52 | 0.13 | 8 / 11 | 34,060 | 33,714 |
| Drift | 0.14 | 0.10 | 41 / 26 | 2,370,031 | 565,153 |

Parallel file seeds and richer records increase peak memory on several
inputs. Reduce `RAYON_NUM_THREADS` to limit concurrent parsing. The older
build only extracted markers from shell scripts. Rust source files in
the workspace changed during development, and these timings include I/O,
startup and rendering. They measure local CLI behavior, not parser speed
in isolation.

## Go, Java, Kotlin and Swift

The Go 1.21.5 comparison ran `go/parser.ParseFile` with
`parser.SkipObjectResolution` under `GOROOT/src`, excluding directories named
`cmd`, `vendor` or `testdata`. Of the parseable files, 2,874 contained at least
one `ast.FuncDecl`. Comparing the multiset of path, name, start line and end
line against top-level `func` and `method` records from `tprs --json` matched
all 38,716 declarations with zero extras. This check excludes interface
members, fields, types and visibility. The blank interface assertion in
[store.go](../tests/tier1/store.go) covers three initial false positives.

Java, Kotlin and Swift have fixture-based checks for nested declarations,
access modifiers, header boundaries and ranges. They have no independent
compiler comparison yet. The Kotlin example has a malformed constructor
parameter. If the grammar stops early at a top-level error, the extractor
retries once with the offending line blanked and retains the recovery flag.
Check `outline.recovered` before relying on completeness. Visibility is
file-local. For example, a Kotlin primary constructor signature still
includes parameters that declare private properties, even when the separate
property records are filtered out.
