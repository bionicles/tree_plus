# Rust language coverage

The audit found 42 case-insensitive extensions in the deferred list at
`dfcf500`, including HTML, whose Python parser returned an empty list.
Rust now emits declarations for all 42. The [gap manifest](language-gaps.tsv)
records the previous state, Rust language, extensions, sample source and
expected declaration. It includes two tests for `.m`. Objective-C directives
select Objective-C and other files use MATLAB.

| CLI audit | Verified routes |
|---|---:|
| Python extensions and special filenames | 84 of 84 |
| Additional routes in the gap manifest | 70 |
| Missing Python routes | 0 |

A route is a lowercased extension, compound suffix or special filename.
The audit counts `.d.ts` separately from `.ts` and includes data formats.
Several aliases can lead to one language. The extra count excludes preexisting
Rust additions such as `.kts` and `.mjs`.

## What the new outlines cover

- Application code includes C#, PHP, Ruby, Scala, Lua, Perl, PowerShell and Tcl.
- Systems and shader files include Zig, Objective-C, WGSL and Metal.
- Functional languages include Haskell, OCaml, F#, Erlang, Common Lisp,
  Emacs Lisp, Clojure, Scheme and Racket.
- Scientific and business code includes Julia, R, MATLAB, Wolfram Language,
  APL, Fortran and COBOL.
- Document and infrastructure support includes HTML titles, headings and named
  landmarks, LaTeX, Isabelle, Terraform and Cap'n Proto.
- The additional language entries cover Blood, Dart, Elixir, Crystal, VBA, SAS,
  GLSL, HCL, CSS, GDScript, Mojo, Gleam, Nix, Solidity, Typst, Vue and Svelte.

[Blood](https://github.com/anomalyco/blood/blob/main/docs/guide/language.md)
outlines cover namespaces, dotted functions, types, traits, implementations,
services, layers and named tests. Function headers retain effect sets and
contracts. `--public` excludes `priv` declarations and `--kind test` finds
test blocks. The scanner also extracts the package name from `package.blood`.

Vue and Svelte use the existing JavaScript, JSX, TypeScript and TSX parsers
for inline script blocks. The parser preserves file line numbers across blocks.
It skips template markup, styles, external script files and unknown script languages.

C# and HTML use Tree-sitter. The other additions use line scanners. They report one declaration per line
at most, with flat names and header ranges. Some parameter lists continue
up to 32 lines and 8 KiB of lookahead. They can miss split declarations or
match text inside strings and comments. They do not validate syntax.
Visibility uses explicit access modifiers and conventions such as Zig and
Gleam exports, local Lua functions and Dart underscores. Other declarations
default to visible. The audit checks representative symbol extraction.
It does not guarantee identical Python formatting, body ranges or every syntax form.

## Additions since alpha.1

- Notebooks map Markdown headings and declarations from Python, Rust, Bash,
  JavaScript or TypeScript code cells. Positions refer to the cell source
  in the JSON file. Output cells are never parsed as code.
- CUDA `__global__` and Python `@triton.jit` functions have kind `kernel`.
  MLIR recognizes named modules and functions.
- Agda, Rocq/Coq, F*, Dafny, TLA+, Idris, Odin, Nim, Hare, V and Carbon
  have line-based outlines. `.v` uses Rocq declaration keywords to distinguish V.
- Astro uses TypeScript frontmatter, HTML headings and inline scripts. SCSS recognizes
  mixins and selectors. JSX arrow components and GraphQL extensions,
  fragments and subscriptions have distinct kinds.
- Dockerfile stages, Helm templates and charts, CUE definitions, Kubernetes
  metadata names and Pulumi YAML resources are recognized. No templates run.
- Groovy, Delphi, ABAP, Apex, Prisma and Roc have line scanners. SQL sources
  recognize PostgreSQL, MySQL and DuckDB DDL, including macros. Use
  `.postgres.sql`, `.mysql.sql` and `.duckdb.sql` for explicit dialects.
  These are static SQL outlines. Database connections are unnecessary.
- Blood service members inherit visibility. Mojo accepts inline attributes
  and Gleam has public filtering tests.

## Reproduce the audit

From the repository root with Python 3 and the default SQLite feature enabled, run

```sh
cargo test --locked --workspace --all-features
python3 tests/check_language_coverage.py target/debug/tprs
```

The script reads Python dispatch with the standard library AST, then checks
the compiled CLI's JSON for a symbol in every probe. Rust tests check the
manifest's exact language, kind, name and starting line. The [fixture
snapshots](../tests/golden/languages.json) check 44 complete label lists
before the tree tests compare counts, markers and surrounding output against
the historical snapshots. Add a failing probe or fixture before changing a rule.

Use the [ranked follow-up list](language-triage.csv) to prioritize richer
parsers, especially for nested scopes, comments and visibility.

## Measure misses and extra declarations

The [accuracy corpus](../tests/accuracy.tsv) specifies filenames, inclusive
line ranges, source URLs, SHA-256 digests and expected names. Zero ranges use
the whole file. The smaller excerpts include unfinished declarations and
negative cases. Some use a different extension to select a dialect. Sources
include GitHub Linguist samples, Anomaly Blood, Triton, Kubernetes, Helm,
DuckDB, Linux, Chromium, Rust, and a few Tree Plus fixtures. Each downloaded
excerpt must match its digest before extraction. Review changed upstream
files before updating hashes or labels.

```sh
python3 tests/accuracy.py target/debug/tprs /tmp/tprs-samples --fetch --check
```

Omit `--fetch` for offline runs after populating the cache. Manual Rust CI
runs include this check. Each row compares exact name multisets, including
duplicate names. Expected names include named fields, table columns and
container declarations. Chart names replace the YAML name key. Local
variables inside functions and SQL constraints are excluded. SQLite cases
compare table names. The test does not measure kinds, spans or binding resolution.

With the first 112 cases, commit `6dbdb2f` returned 232 matches, two misses
and ten extras. The misses were a truncated JavaScript function and an Astro
heading. Extras included shader macros, local bindings, repeated Erlang
clauses and a SQL constraint. The updated scanner matched all 234 labels.
Six additional samples contributed 20 matches, including three complete
files from the benchmark repositories. The final set covers 118 cases in
110 language, framework or format groups. These small examples were used
to improve extraction. They are regression tests and cannot establish
accuracy on an arbitrary project.

Next, prioritize grammar-backed SQL for nested table and view definitions,
then syntax-aware scopes for OCaml and GDScript. Add independent projects
and whole-file labels before using these results to estimate precision or recall.
