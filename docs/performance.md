# Extraction benchmarks

The published x86-64 Linux alpha.1 ran three uncached `--stats` scans per
source tree with four Rayon workers. Values include process startup. The OS
page cache remained warm. Measurements on this shared Cloud host can vary.

| Selected checkout | Declarations | Wall time in seconds | Median | Peak RSS in KiB |
|---|---:|---|---:|---:|
| Chromium base | 74,009 | 4.781, 5.199, 3.189 | 4.781 | 45,788 |
| Linux | 492,195 | 5.580, 5.127, 7.238 | 5.580 | 42,816 |
| Rust | 189,443 | 12.348, 11.841, 10.832 | 11.841 | 404,644 |

These are selected directories. Whole-checkout totals, peak memory for JSON
and accuracy cannot be inferred from declaration counts. Diagnostics from
unsupported or malformed files are excluded from the report.

- [Linux](https://github.com/torvalds/linux/tree/4282ca8931bb8199f569bb2bb46752b22b6b31f4) used cone-mode sparse checkout of `kernel include/linux fs net`.
- [Rust](https://github.com/rust-lang/rust/tree/8fa4b7bfca30a67e44bb3fd5bb0ce33099975313) used cone-mode sparse checkout of `compiler library`.
- Chromium used the Gitiles `refs/heads/main/base.tar.gz` archive unpacked in `chromium/base`. The archive SHA-256 was `3a8868f549e315222035708ee14c0c4669f32a0df8d065511c8a44a9cda43810`. The branch pointed to `50dce9c5743168395beaee2acfe2f0f06081573a` when checked separately.

Run the same measurements on Linux with existing checkouts.

```sh
python3 tests/performance.py /path/to/tprs chromium linux rust
```

With no checkout arguments, Linux CI requires all 12,800 generated declarations
across C, Rust, TypeScript and Python, a median under or equal to 2 seconds and
peak RSS at most 128 MiB. The local debug baseline was 0.428 seconds and
15,684 KiB. These conservative ceilings catch large regressions on shared
runners. They do not impose a memory cap on the entire process.

`python3 tests/robustness.py target/debug/tprs 12` runs deterministic mutations
across the route corpus, including truncated inputs, Unicode and malformed
databases. It checks successful traversal, ordered parent indices and valid
ranges. CI runs six rounds. This is bounded smoke coverage.
