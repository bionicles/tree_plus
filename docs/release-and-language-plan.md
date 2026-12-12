# Rust release and language plan

Snapshot taken 2026-12-12. Lean support has merged. See [Tier 1 validation](tier1.md) for the Rust extractor updates. Publishing remains future work.

## 1. Make the CLI installable from crates.io

**Proposed outcome.** A user runs `cargo install tree_plus --locked --bin tprs` without displacing the Python command. Installing both Rust binaries remains possible. Keep the library as `tree_plus_core`. Rename the CLI package from `tree_plus_cli` to `tree_plus` if the registry name is available. Keep the directory name to avoid breaking local installs.

### Packaging evidence

- The workspace is at `2.0.0-alpha.1`. The manifest builds `tprs` and `tree_plus` from one file. Cargo warns about the duplicate target path.
- `cargo package --allow-dirty --offline --no-verify -p tree_plus_cli` failed because the path dependency on `tree_plus_core` lacks a version. The equivalent core command produced an archive and warned that locked `pin-project-lite 0.2.17` was yanked. This check did not verify the packaged build.
- Neither package list included the root license, README or shared test fixtures. Several integration tests reach outside the package. Test the checkout and the distributed artifacts separately.
- The crates.io API returned 404 for `tree_plus`, `tree_plus_cli`, `tree_plus_core` and `tprs` at inspection time. Recheck names, hyphen equivalents, ownership and publishing credentials before choosing final names. A lookup does not reserve a name.

### Release sequence

1. Choose a matching prerelease version for both packages. Add a matching version requirement alongside the core path in the CLI manifest. Keep the version in sync when cutting releases. Move the common entry point to a module with two small binary wrappers. Update package references, README install examples, CI and benches together.
2. Include package-specific README files, dual license text, repository, keywords, categories and a tested minimum Rust version. Resolve the yanked lockfile entry with a targeted update. Review `cargo package --list` for both packages. Keep fixtures portable or explicitly run checkout-only tests in workspace CI.
3. Require formatting, Clippy with warnings denied, workspace tests on Linux/macOS/Windows, a core build without SQLite and real CLI smoke tests. Before calling the release stable, cover symlink loops, ignored seed ancestors, Unicode byte boundaries in source slices, malformed files, early pipe closure and large inputs. Track time and peak memory on pinned inputs. Test both binary names.
4. In a clean checkout, verify `cargo package -p tree_plus_core` and `cargo publish --dry-run -p tree_plus_core`. Test the CLI against the packaged core in a temporary registry or isolated project. A standalone CLI dry run against crates.io may need the core version to be indexed first.
5. At release time, publish the core first. Once it resolves from the registry, repeat package verification and the publish dry run for the CLI using its final package name. Inspect contents, publish the CLI, then install from the registry into an empty temporary root with the exact version and `--locked`. Check help, version, both binaries, the Lean examples and a mixed-language tree. Record checksums and tag the tested revision.

Cargo references: [publishing](https://doc.rust-lang.org/cargo/reference/publishing.html), [multiple dependency locations](https://doc.rust-lang.org/cargo/reference/specifying-dependencies.html#multiple-locations), [publish dry runs](https://doc.rust-lang.org/cargo/commands/cargo-publish.html).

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
