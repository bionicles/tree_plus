"""Linux benchmark. Without paths, enforce the CI limits on a generated corpus."""
import argparse
import os
from pathlib import Path
import re
import statistics
import subprocess
import sys
import tempfile
import time


def benchmark(binary, path, runs=3):
    times, peaks, counts = [], [], []
    for _ in range(runs):
        with tempfile.TemporaryFile() as out:
            start = time.monotonic()
            with subprocess.Popen([binary, "--stats", path], stdout=out,
                                  stderr=subprocess.DEVNULL,
                                  env=dict(os.environ, RAYON_NUM_THREADS="4")) as child:
                _, status, usage = os.wait4(child.pid, 0)
                child.returncode = os.waitstatus_to_exitcode(status)
                if child.returncode:
                    raise RuntimeError(f"scan exited with {child.returncode}")
            times.append(time.monotonic() - start)
            peaks.append(usage.ru_maxrss)
            out.seek(0)
            counts.append(sum(map(int, re.findall(rb"  (\d+) declarations ", out.read()))))
    print(f"{path}  declarations={counts}  seconds={[round(t, 3) for t in times]}"
          f"  peak_KiB={max(peaks)}")
    if len(set(counts)) != 1 or not counts[0]:
        sys.exit("Unstable or empty extraction")
    return statistics.median(times), max(peaks), counts[0]


def check(binary):
    with tempfile.TemporaryDirectory() as tmp:
        for suffix, template in [
            ("rs", "pub fn probe_{}() {{}}"),
            ("py", "def probe_{}(): pass"),
            ("c", "int probe_{}(void) {{ return 0; }}"),
            ("ts", "export function probe_{}() {{}}"),
        ]:
            for i in range(32):
                (Path(tmp) / f"probe{i}.{suffix}").write_text(
                    "".join(template.format(j) + "\n" for j in range(100)))
        elapsed, peak, count = benchmark(binary, tmp)
        if count != 12800 or elapsed > 2 or peak > 128 * 1024:
            sys.exit("Expected 12800 declarations, median <= 2 s and peak <= 128 MiB")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary")
    parser.add_argument("directories", nargs="*")
    parser.add_argument("--runs", type=int, default=3, help="Scans per checkout (CI always uses three)")
    args = parser.parse_args()
    if args.runs < 1:
        parser.error("--runs must be positive")
    if not args.directories:
        check(args.binary)
    for directory in args.directories:
        benchmark(args.binary, directory, args.runs)
