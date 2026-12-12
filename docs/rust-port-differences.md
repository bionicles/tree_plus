# Intentional Differences from the Python Implementation

The [Rust CLI guide](../README.md#map-a-codebase-with-rust) describes the
current declaration views. Legacy captures remain under `tests/golden/legacy`.
The parity tests check changed labels against `tests/golden/tier1.json`
before comparing the surrounding tree with its historical snapshot.
The CLI tests check the new tree directly against `tests/golden/tier1.txt`.

## Output differences (version-1 languages)

1. **TensorFlow flag special case removed.** Legacy `parse_file` special-cased
   `.cc`/`.h` files whose path contained "tensorflow" and whose name contained
   "flags", emitting `Flag('...')` components. Deliberately dropped (decision:
   too project-specific for a general tool). `tensorflow_flags.h` still gets
   full C/C++ extraction. The parity test pins the exact remaining components.

2. **String literals are no longer mistaken for code.** The legacy TS regex
   emitted `  return("Standalone function with parameters")` because the
   string contains the word "function". Tree-sitter does not parse string
   contents, so this artifact is gone.

3. **Structural declarations.** Python async functions and Rust restricted
   visibility are included. TypeScript preserves type predicates, overloads
   and declaration files. Calls are omitted from JS/TS outlines. Bash
   exports and aliases show names without their assigned values.
   C outlines include prototypes, render typedef aliases with the record
   header and omit control flow and calls inside function bodies.
   Go includes grouped types, generic declarations and empty functions.
   Java, Kotlin and Swift now emit declarations with lexical parents.

4. **Traversal.** Package entry points such as `__init__.py` are included.
   Empty filters stay empty and recursive scans skip directory symlinks.

## Binary name / migration

The Rust CLI builds two identical binaries: `tree_plus` (legacy-compatible
name) and `tprs` (alias that avoids PATH collisions with the Python
`tree_plus` entry point, e.g. from a conda env). Install one or both:

```
cargo install --path crates/tree_plus_cli --bin tprs        # alias only
cargo install --path crates/tree_plus_cli                   # both binaries
```

## Behavioral differences

5. **Tokenizers.** Only the default word-count tokenizer (`wc`: tokens =
   characters / 4) is implemented. `-t` / `-T gpt4o` produce an explicit
   error instead of importing tiktoken. (`-T wc` is accepted.)

6. **Web modes are deferred.** URL seeds, `--yc`/`--hn`, `-m`, and
   `-l` are not implemented; Rust uses `-n` for declaration line ranges. Local
   filesystem mode is complete.

7. **Output is plain text.** The CLI accepts `-s` for compatibility.

8. **Timeouts.** The CLI accepts `--timeout` for compatibility. The
   extractors do not implement a per-file timeout.

9. **Sort tie-breaking.** Names that differ only by case (identical natural
   sort keys) fall back to raw byte order in Rust; Python fell back to
   filesystem enumeration order (nondeterministic). Deterministic on purpose.

10. **`COLUMNS`/TTY width.** When piped, output wraps at width 80 exactly like
    the legacy `into_str()`. Interactive terminals use the real width, like
    the legacy CLI did; `TREE_PLUS_UPDATE_README=YES` forces 128. The legacy
    interactive renderer also applied `tab_size=2` and rich markup; the Rust
    CLI always renders the deterministic plain-text form (tab size 8).

11. **`read_file` caching.** The legacy cached file contents process-wide
    (`lru_cache`); the port reads files once per run with no global cache.

12. **Deferred-language files** (see docs/language-roadmap.md) still appear
    in trees with correct counts and TODO/BUG/NOTE markers, but no language
    components. The legacy goldens for those languages are kept as the
    contract for future ports (`tests/golden/legacy/components/`).
