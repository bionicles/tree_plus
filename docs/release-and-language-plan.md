# Rust release and language plan

## 1. Ship the Rust CLI

[2.0.0-alpha.1](https://github.com/bionicles/tree_plus/releases/tag/v2.0.0-alpha.1)
ships the Rust CLI as checksummed archives for x86-64 Linux, Apple Silicon macOS
and x86-64 Windows. See the [installation guide](../README.md#install) for
Homebrew and source installs. Use the GitHub source build for changes since
alpha.1, including the [agent queries](../README.md#repository-intelligence-on-main).

The CLI package is now `tree_plus` and shares its implementation between two
entry points. Its exact `tree_plus_core` dependency allows Cargo to stage
both packages together. Both archives include README and license files.
Workspace packaging and a publish dry run passed for the prerelease.
Registry publication still requires an authorized crates.io publisher.
Follow [the release checklist](releasing.md) on the tagged commit to publish
the same source as the binaries, then verify an isolated install from the registry.

Before stable, set and test a minimum Rust version, confirm registry installation
and review the [benchmark results](performance.md) and the
[open-source accuracy corpus](language-roadmap.md#measure-misses-and-extra-declarations).

## 2. Triage every language from the chart

The screenshot matches [GitHub Language Trends](https://guenhter.github.io/githubstats/) with **Pull-request count** selected. All 27 visible labels match the November 2026 ordering. **Show all** expands the legend to 50 entries. Clicking labels toggles their lines. The table shows 100. The [underlying monthly data](https://guenhter.github.io/githubstats/data/stats/language-ratings-all-pr-count.jsonl) contains 426 November rows, all included in [language-triage.csv](language-triage.csv).

To reproduce the order, keep rows with `month == "2026-11"` and stable-sort on descending `percentage`. Preserve input order for ties, including rounded zeros. The percentages measure GitHub activity under the source's filtering and attribution rules. They are a prioritization aid. They do not measure correctness, users, bytes of code or a language's mathematical importance.

| Batch | Rank | Cumulative PR share¹ | Work |
|---|---:|---:|---|
| Active lines | 1–11 | 85.44% | Audit TypeScript, Python, Rust, JavaScript, Go, Java, Lean, C++ and C. Add HTML and C#. |
| Rest of screenshot | 12–27 | 95.98% | Audit Shell, Kotlin and Swift. Add PHP. Include CSS, Dart, HCL, PLpgSQL, Ruby, MDX, Nix, Vue, GDScript, OCaml, Julia and Lua. |
| Expanded legend | 28–50 | 98.41% | Start with notebooks, PowerShell, Go templates, Svelte, Zig and Scala. Use the specific fixture targets in the CSV. |
| Rest of table | 51–100 | — | Audit existing dispatch and deferred fixtures before choosing new grammars. |
| Remaining source rows | 101–426 | — | Group by syntax family and file detection. Record explicit decisions for data formats, generated languages and ambiguous extensions. |

¹ Sum of rounded monthly percentages. Refresh the frozen ordering only as an explicit planning change.

The CSV records a first routing assessment from [Rust dispatch](../crates/tree_plus_core/src/extract/mod.rs) and the [port inventory](language-roadmap.md). `extractor` means a route exists, `partial` means a related parser or special filename handles some cases, `deferred` indicates a legacy lead, `stub` flags HTML's empty legacy parser, and `unmapped` means detection still needs investigation. These labels are starting points. A passing fixture alone cannot establish full support.

### What qualifies as fixed

1. Pin a small real-world source example and its provenance, plus an adversarial example. For each extension or special filename, test direct files, folders, globs and concise mode. Check that an unsupported file cannot silently pass as supported just because it has a TODO.
2. Specify which units matter, how to disambiguate formats and what to omit. Use independent parser or compiler data where possible. Compare declaration identities, order, signature boundaries and line ranges, including the last declaration. Track misses and false positives separately.
3. Check multiline constructs, comments, quoted keywords, Unicode, invalid input and giant bodies. Confirm useful rendered output at narrow widths. When legacy goldens encode errors, fix the expectation and retain a regression for the actual defect.
4. Track ranges at extraction time. Extend `-n` one extractor at a time using source node positions. Avoid searching for a rendered label inside a file. Keep visibility and trust semantics language-specific.
5. Record a fixture, test command, known gaps and measured cost for each completed row. Keep separate work for mathematical languages such as Rocq, Isabelle, Agda, Dafny, F*, SMT, Julia and Wolfram Language even if their PR shares are small.

### Lean as the first check

On the 86-file Drift snapshot, Lean 4.36's command parser accepted 84 files using Init syntax. For 8,880 declarations in those files, the Rust CLI's normalized signatures and inclusive ranges agreed with the parser. All 103 structure and inductive previews in that subset matched. The two remaining files, `DriftZhukVM.lean` and `DriftZqCdclVM.lean`, had parse errors during migration. Recheck after the upstream edits settle.

The first source-only check missed a real truncation: a pipe can start an equation **or** a branch of a match inside a proposition. [Outline.lean](../tests/lean/Outline.lean) pins both cases. Future audits should compare Lean's `declSig` or `optDeclSig` end with the displayed statement, and the enclosing declaration end with the displayed range. Unwrap `set_option … in` commands. Do not count recovered syntax as ground truth.
