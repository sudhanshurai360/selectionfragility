# Speed gates for 3b (PARITY.md 8.7.6)

`speed_gate.py` (Python package) and `speed_gate.R` (R package) are the full definition of the gates:
pinned data, call inputs, repeat counts, timers, limits and the results check all live in the scripts.

## Usage

    cd parity/tools
    python -I speed_gate.py <baseline_dir> <candidate_dir> [--report-only] [--gates G1,G2,...] [--quick]
    Rscript speed_gate.R <baseline_dir> <candidate_dir> [--report-only] [--gates G0,G1,...] [--quick]

The Python children reuse the parent's interpreter, so run it in the environment of
`requirements-parity.txt` (NumPy, SciPy, pandas, arch); R needs devtools.

- `<baseline_dir>`: `git archive` export of the pinned baseline (Python `ca02a7d`, R `8e54944`). In gate
  mode the scripts fingerprint its package sources and refuse any other directory; `--report-only` accepts
  any baseline (e.g. `v1.0.4` / `5b9463b`).
- `<candidate_dir>`: a copy of the working tree (`git ls-files -co --exclude-standard`).
- Python loads `<dir>/src` (run with `python -I`); R loads with `devtools::load_all(<dir>)`. Every
  child prints the path it loaded the package from and refuses to run if it is not `<dir>`.

Default (gate mode): six child processes alternate old, new, old, new, old, new. Each times every
selected call (warm-up run, then the minimum of 7 runs of r calls; side minimum over its 3 processes;
ratio = candidate / baseline) and applies the 8.7.6 limits. A call fails if its ratio is over the limit,
if one baseline run took under 10 ms (raise its r in `REPEATS`), or if any result differs: names, integers,
booleans, report text and stability exactly, non-finite values exactly, other floats to 1e-12, the
`breakdown_number` pair, and every process on a side must agree. There is no list of accepted
differences. G0 (R only) fails unless the baseline times `.fsum` and the candidate `.xsum`. Failing gates
get one rerun of the whole alternation; a gate fails only if both runs fail. Output: one line per timed
call, one `Gn: PASS|FAIL` line per gate, and `RESULT:`. Exit 1 on failure; an empty or repeated `--gates`
is refused.

- `--gates`: subset. Python: G1-G6 (G0 is R-only and is skipped with a note). R: G0-G6.
- `--report-only`: one process per side, no limits, results printed (marked same/differ), exit 0. By
  default also runs the extras X-grid (K = 50, 200 x T = 12, 200, 2000, 5000; `winner_stability`
  n_boot 200, `pivot_agreement` n_boot 50), X-regret (`selection_regret` at G3) and X-1e6 (K = 10,
  T = 1e6, G5's weights, `winner_stability` n_boot 10), with N = 3 and r = 1. Used against `v1.0.4` /
  `5b9463b` for the release notes.
- `--quick`: smoke tests only (r = 1, N = 1, no warm-up, no rerun; still the six-process alternation).
  Times are cold first calls and mean nothing (R's G0 at n = 200 typically shows "would FAIL"); it prints
  `RESULT: SMOKE TEST ONLY` and always exits 0.
- Self-test (8.7.6): run the baseline export as both sides with `SPEED_GATE_SELFTEST=1` and
  `--gates G1,G2,G3,G4,G5,G6` (G0 fails by design there, since both sides time `.fsum`); it must pass. With `SPEED_GATE_SELFTEST_DELAY=<seconds>`
  (every timed call in the candidate processes sleeps that long; the delay is added, not multiplied, so it
  must exceed 1.5 times the slowest gated baseline call for every gate, G6's 2.5 limit included: G6's calls
  took up to about 8 s in a quick run, so use 15 s) every gate must fail.

Run real gates only on an idle machine (no test suites or other benchmarks running); macOS arm64 binds.
