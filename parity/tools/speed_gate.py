#!/usr/bin/env python3
"""Speed gates for the Python package (parity/PARITY.md 8.7.6). This script is the full definition of
the gates: data, call inputs, repeat counts, timers, limits and the results check all live here.

Usage:
    python -I speed_gate.py <baseline_dir> <candidate_dir> [--report-only] [--gates G1,G2,...] [--quick]

<baseline_dir> / <candidate_dir> are repository roots (a `git archive` export of the baseline commit, a
copy of the working tree for the candidate); each child process loads the package from <dir>/src and
prints the path it loaded it from.

Gate mode (default): six child processes alternate baseline, candidate, baseline, candidate, baseline,
candidate. Each child builds the pinned data outside the timed region, muffles warnings, and times every
selected call with time.perf_counter(): one warm-up run, then the minimum of N = 7 runs, one run being r
calls (r fixed below per gate/function/variant, so that one baseline run takes at least 10 ms) divided by
r. Each side takes the minimum over its three processes; ratio = candidate / baseline. The candidate's
results must match the baseline's (names, k, removed, stability, report text, booleans and other
non-floats exactly; floats to 1e-12 relative). A gate fails when any of its calls exceeds its limit or
its results differ. Failing gates get one rerun of the whole six-process alternation; a gate fails only
if it fails both times (both are printed). Exit status 1 on any failure.

--report-only: one process per side, no limits, results printed (and marked same/differs) but not
compared, exit 0. Also times the extras of 8.7.6 (leaderboard grid, selection_regret at G3, K = 10,
T = 1e6 with G5's weights), selectable as X-grid, X-regret, X-1e6 in --gates.

--quick: smoke tests only (r = 1, no warm-up, N = 1). Its times mean nothing; never use it for a gate.

Self-test hook: SPEED_GATE_SELFTEST_DELAY=<seconds> makes every timed call in the CANDIDATE processes
sleep that long (an artificial delay). Self-test: the baseline export as both sides with SPEED_GATE_SELFTEST=1
passes without the delay and fails with it.

G0 is R-only (8.7.6 table); this script has no G0.
"""
import argparse
import hashlib
import importlib
import json
import math
import os
import subprocess
import sys
import tempfile
import time
import warnings

# ----------------------------------------------------------------------------------------------------
# Constants of the gates
# ----------------------------------------------------------------------------------------------------

N_RUNS = 7                 # minimum over N runs per process, after one warm-up run
N_RUNS_EXTRAS = 3          # report-only extras (leaderboard grid, selection_regret, T = 1e6)
REL_TOL = 1e-12            # floats in the results check
MIN_BASELINE_RUN_S = 0.010 # one baseline run must take at least 10 ms (a shorter one fails the call)
# G5's decay ratio, parsed from a hex literal (the double nearest 0.99; never typed as a decimal).
G5_RATIO = float.fromhex("0x1.fae147ae147aep-1")
assert G5_RATIO.hex() == "0x1.fae147ae147aep-1"

# The pinned baseline (8.7.6): the package sources of this commit, fingerprinted so a wrong baseline_dir
# (e.g. the candidate itself) is refused.
BASELINE_COMMIT = "ca02a7d"
BASELINE_FINGERPRINT = "22bc643c20e63bfd6e8fa4b05a3216bc1d54eb9b3bf7bede4e2a719a96bb7c0d"


def baseline_fingerprint(pkg_dir):
    root = os.path.join(pkg_dir, "src", "selection_fragility")
    h = hashlib.sha256()
    for dirpath, dirnames, files in os.walk(root):
        dirnames[:] = sorted(d for d in dirnames if d != "__pycache__")
        for f in sorted(files):
            if f.endswith(".py"):
                full = os.path.join(dirpath, f)
                h.update(os.path.relpath(full, root).encode() + b"\0")
                with open(full, "rb") as fh:
                    h.update(fh.read() + b"\0")
    return h.hexdigest()


ALL_GATES = ["G1", "G2", "G3", "G4", "G5", "G6"]
EXTRAS = ["X-grid", "X-regret", "X-1e6"]

# Results that compare exactly even though they are floats (8.7.6: "stability ... exactly").
EXACT_FLOAT_KEYS = {"stability", "winner_stability"}

# 8.7.6: results must match; there is no list of accepted differences.

# Limits (8.7.6 table). Every gated call is in exactly one class.
UF, BB = "user-facing", "building block"
LIMITS = {
    "G1": {UF: 1.5, BB: 3.0},
    "G2": {UF: 1.5, BB: 3.0},
    "G3": {UF: 2.0, BB: 5.0},
    "G4": {UF: 2.0, BB: 5.0},
    "G6": {UF: 2.5},
}
G5_LIMITS = {"winner_stability": 2.5, "pivot_agreement": 2.0, "decision_breakdown": 2.0,
             "pooled_winner": 5.0, "breakdown_number": 5.0}

# Repeat counts r per (gate, variant, function): one baseline run (r calls) takes at least 10 ms on
# macOS arm64. Calibrated 2026-11-21 on ca02a7d from warm single-call times (min of 3): r ~ 20 ms / call
# time, r = 1 for calls of 10 ms or more. The script flags any baseline run under 10 ms in its output.
REPEATS = {
    ("G1", "unweighted", "pooled_winner"): 2000,
    ("G1", "unweighted", "breakdown_number"): 2000,
    ("G1", "unweighted", "winner_stability"): 1,
    ("G1", "unweighted", "pivot_agreement"): 2,
    ("G1", "unweighted", "resolution_report"): 5,
    ("G2", "unweighted", "pooled_winner"): 1000,
    ("G2", "unweighted", "breakdown_number"): 1000,
    ("G2", "unweighted", "winner_stability"): 1,
    ("G2", "unweighted", "pivot_agreement"): 1,
    ("G2", "unweighted", "resolution_report"): 4,
    ("G2", "unweighted", "fragility"): 1,
    ("G2", "unweighted", "report"): 2,
    ("G2", "unweighted", "compare"): 1,
    ("G2", "weighted", "pooled_winner"): 1000,
    ("G2", "weighted", "breakdown_number"): 1000,
    ("G2", "weighted", "winner_stability"): 1,
    ("G2", "weighted", "pivot_agreement"): 1,
    ("G2", "weighted", "resolution_report"): 60,
    ("G2", "weighted", "fragility"): 1,
    ("G2", "weighted", "report"): 30,
    ("G2", "weighted", "compare"): 2,
    ("G3", "unweighted", "pooled_winner"): 200,
    ("G3", "unweighted", "breakdown_number"): 200,
    ("G3", "unweighted", "winner_stability"): 1,
    ("G3", "unweighted", "pivot_agreement"): 1,
    ("G3", "unweighted", "resolution_report"): 1,
    ("G4", "unweighted", "pooled_winner"): 30,
    ("G4", "unweighted", "breakdown_number"): 15,
    ("G4", "unweighted", "winner_stability"): 1,
    ("G5", "decaying", "pooled_winner"): 30,
    ("G5", "decaying", "breakdown_number"): 30,
    ("G5", "decaying", "winner_stability"): 1,
    ("G5", "decaying", "pivot_agreement"): 1,
    ("G5", "decaying", "decision_breakdown"): 3,
    ("G6", "T12", "winner_stability"): 1,
    ("G6", "T12", "pivot_agreement"): 1,
    ("G6", "T200", "winner_stability"): 1,
    ("G6", "T200", "pivot_agreement"): 1,
}

# ----------------------------------------------------------------------------------------------------
# Pinned data (no RNG)
# ----------------------------------------------------------------------------------------------------


def pinned_losses(np, K, T):
    """x[k, t] = 1 + k/100 + ((7919 t + 104729 k) mod 1009) / 1009 - 0.5, models m1..mK, t = 1..T."""
    t = np.arange(1, T + 1, dtype=np.int64)
    L = {}
    for k in range(1, K + 1):
        q = ((7919 * t + 104729 * k) % 1009) / 1009
        L[f"m{k}"] = 1 + k / 100 + q - 0.5
    return L


def weighted_w(np, T):
    """w[t] = 1 + (t mod 7) / 7."""
    t = np.arange(1, T + 1, dtype=np.int64)
    return 1 + (t % 7) / 7


def decaying_w(np, T):
    """G5: w[T] = 1, w[t-1] = w[t] * r in an explicit loop (never cumprod, never **)."""
    w = [0.0] * T
    w[T - 1] = 1.0
    for i in range(T - 1, 0, -1):
        w[i - 1] = w[i] * G5_RATIO
    return np.array(w, dtype=np.float64)


# ----------------------------------------------------------------------------------------------------
# Child process: build inputs, time, record results
# ----------------------------------------------------------------------------------------------------


def _subset(np, L, w, n):
    return {k: v[:n].copy() for k, v in L.items()}, (None if w is None else w[:n].copy())


def build_calls(sf, np, gate):
    """Return [(variant, function, thunk)] for one gate. All inputs are built here, outside the timer."""
    LossPanel = sf.LossPanel
    calls = []

    def panel(L, w, T):
        return LossPanel.from_losses(L, weights=w, labels=list(range(1, T + 1)))

    def bn_pair(L, w, T):
        # la = the pooled winner, lb = decision_breakdown's binding opponent of the variant's panel;
        # w = ones(T) when unweighted (breakdown_number refuses None).
        champ = sf.pooled_winner(L, w)
        opp = sf.decision_breakdown(L, w)[1]
        return champ, opp, (np.ones(T) if w is None else w)

    def block_calls(variant, L, w, T, names):
        """The calls named in `names` on panel (L, w); returns [(variant, fn, thunk, meta)]."""
        out = []
        for fn in names:
            if fn == "pooled_winner":
                out.append((variant, fn, (lambda L=L, w=w: sf.pooled_winner(L, w)), {}))
            elif fn == "breakdown_number":
                a, b, ww = bn_pair(L, w, T)
                la, lb = L[a], L[b]
                out.append((variant, fn, (lambda la=la, lb=lb, ww=ww: sf.breakdown_number(la, lb, ww)),
                            {"pair": [a, b]}))
            elif fn == "winner_stability":
                nb = names[fn]
                out.append((variant, fn, (lambda L=L, w=w, nb=nb: sf.winner_stability(L, w=w, n_boot=nb)), {}))
            elif fn == "pivot_agreement":
                nb = names[fn]
                if nb is None:
                    out.append((variant, fn, (lambda L=L, w=w: sf.pivot_agreement(L, w=w)), {}))
                else:
                    out.append((variant, fn, (lambda L=L, w=w, nb=nb: sf.pivot_agreement(L, w=w, n_boot=nb)), {}))
            elif fn == "resolution_report":
                P = panel(L, w, T)
                out.append((variant, fn, (lambda P=P: sf.resolution_report(P)), {}))
            elif fn == "report":
                P = panel(L, w, T)
                out.append((variant, fn, (lambda P=P: sf.report(P)), {}))
            elif fn == "fragility":
                out.append((variant, fn, (lambda L=L, w=w: sf.fragility(L, w=w)), {}))
            elif fn == "compare":
                Lp, wp = _subset(np, L, w, T - 10)
                prev = panel(Lp, wp, T - 10)
                cur = panel(L, w, T)
                out.append((variant, fn, (lambda prev=prev, cur=cur: sf.compare(prev, cur)), {}))
            elif fn == "decision_breakdown":
                out.append((variant, fn, (lambda L=L, w=w: sf.decision_breakdown(L, w)), {}))
            elif fn == "selection_regret":
                out.append((variant, fn, (lambda L=L, w=w: sf.selection_regret(L, w=w)), {}))
            else:
                raise AssertionError(fn)
        return out

    # n_boot: None = the function's default; an int = the value 8.7.6 pins.
    g1 = {"pooled_winner": None, "breakdown_number": None, "winner_stability": 2000,
          "pivot_agreement": None, "resolution_report": None}
    if gate == "G1":
        T = 12
        calls += block_calls("unweighted", pinned_losses(np, 2, T), None, T, g1)
    elif gate == "G2":
        T = 200
        L = pinned_losses(np, 5, T)
        names = dict(g1, fragility=None, report=None, compare=None)
        calls += block_calls("unweighted", L, None, T, names)
        calls += block_calls("weighted", L, weighted_w(np, T), T, names)
    elif gate == "G3":
        T = 5000
        calls += block_calls("unweighted", pinned_losses(np, 10, T), None, T,
                             {"pooled_winner": None, "breakdown_number": None, "winner_stability": 200,
                              "pivot_agreement": None, "resolution_report": None})
    elif gate == "G4":
        T = 60000
        calls += block_calls("unweighted", pinned_losses(np, 10, T), None, T,
                             {"pooled_winner": None, "breakdown_number": None, "winner_stability": 50})
    elif gate == "G5":
        T = 60000
        calls += block_calls("decaying", pinned_losses(np, 10, T), decaying_w(np, T), T,
                             {"pooled_winner": None, "breakdown_number": None, "winner_stability": 50,
                              "pivot_agreement": 20, "decision_breakdown": None})
    elif gate == "G6":
        for T in (12, 200):
            calls += block_calls(f"T{T}", pinned_losses(np, 200, T), None, T,
                                 {"winner_stability": 200, "pivot_agreement": None})
    elif gate == "X-grid":
        for K in (50, 200):
            for T in (12, 200, 2000, 5000):
                calls += block_calls(f"K{K}_T{T}", pinned_losses(np, K, T), None, T,
                                     {"winner_stability": 200, "pivot_agreement": 50})
    elif gate == "X-regret":
        T = 5000
        calls += block_calls("G3", pinned_losses(np, 10, T), None, T, {"selection_regret": None})
    elif gate == "X-1e6":
        T = 1_000_000
        calls += block_calls("K10_T1e6_decaying", pinned_losses(np, 10, T), decaying_w(np, T), T,
                             {"winner_stability": 10})
    else:
        raise SystemExit(f"unknown gate {gate}")
    return calls


def normalize(np, obj):
    """A JSON-safe copy of a result: dict/list/str/int/float/bool/None."""
    if obj is None or isinstance(obj, (bool, str)):
        return obj
    if isinstance(obj, np.bool_):
        return bool(obj)
    if isinstance(obj, (int, np.integer)):
        return int(obj)
    if isinstance(obj, (float, np.floating)):
        return float(obj)
    if isinstance(obj, dict):
        return {str(k): normalize(np, v) for k, v in obj.items()}
    if isinstance(obj, (list, tuple, np.ndarray)):
        return [normalize(np, v) for v in (obj.tolist() if isinstance(obj, np.ndarray) else obj)]
    if hasattr(obj, "__dict__"):
        return {"__class__": type(obj).__name__, **{k: normalize(np, v) for k, v in vars(obj).items()}}
    return {"__repr__": repr(obj)}


def shape_result(np, fn, res):
    r = normalize(np, res)
    arity = {"winner_stability": 2, "decision_breakdown": 3, "breakdown_number": 2}
    if fn in arity and (not isinstance(r, list) or len(r) != arity[fn]):
        return {"unexpected_shape": r}  # differs from the baseline's shape, so the results check fails
    if fn == "winner_stability":
        return {"stability": r[0], "freq": r[1]}
    if fn == "decision_breakdown":
        return {"k": r[0], "binding_opponent": r[1], "removed": r[2]}
    if fn == "breakdown_number":
        return {"k": r[0], "removed": r[1]}
    return r


def child_main(pkg_dir, side, idx, gates, quick, out_path):
    src = os.path.join(os.path.abspath(pkg_dir), "src")
    sys.path.insert(0, src)
    warnings.simplefilter("ignore")
    import numpy as np
    sf = importlib.import_module("selection_fragility")
    loaded = os.path.abspath(sf.__file__)
    print(f"  [{side} {idx}] selection_fragility loaded from {loaded}", flush=True)
    if not loaded.startswith(src + os.sep):
        raise SystemExit(f"loaded {loaded}, not from {src}: refusing to time an installed package")
    delay = float(os.environ.get("SPEED_GATE_CHILD_DELAY", "0") or 0)
    out = {"side": side, "loaded_from": loaded, "calls": []}
    for gate in gates:
        n_runs = N_RUNS_EXTRAS if gate.startswith("X-") else N_RUNS
        for variant, fn, thunk, meta in build_calls(sf, np, gate):
            r = 1 if (quick or gate.startswith("X-")) else REPEATS[(gate, variant, fn)]
            if delay > 0:
                inner = thunk
                def thunk(inner=inner):  # noqa: E306 -- the self-test's artificial delay
                    time.sleep(delay)
                    return inner()
            result = None
            if not quick:  # warm-up run (r calls)
                for _ in range(r):
                    result = thunk()
            best = math.inf
            for _ in range(1 if quick else n_runs):
                t0 = time.perf_counter()
                for _ in range(r):
                    result = thunk()
                best = min(best, (time.perf_counter() - t0) / r)
            out["calls"].append({"gate": gate, "variant": variant, "fn": fn, "r": r, "time": best,
                                 "run_time": best * r, "meta": meta,
                                 "result": shape_result(np, fn, result)})
    with open(out_path, "w") as f:
        json.dump(out, f)


# ----------------------------------------------------------------------------------------------------
# Parent: alternate processes, compare, apply limits
# ----------------------------------------------------------------------------------------------------


def limit_for(gate, variant, fn):
    if gate == "G5":
        return G5_LIMITS[fn], (BB if fn in ("pooled_winner", "breakdown_number") else UF)
    if fn in ("pooled_winner", "breakdown_number"):
        cls = BB
    elif gate == "G2" and variant == "weighted" and fn in ("report", "resolution_report"):
        cls = BB
    else:
        cls = UF
    return LIMITS[gate][cls], cls


def diff_results(a, b, path=""):
    """List of differences between baseline result a and candidate result b."""
    key = path.rsplit("/", 1)[-1]
    if isinstance(a, bool) or isinstance(b, bool) or a is None or b is None or isinstance(a, str):
        return [] if (type(a) is type(b) and a == b) else [f"{path or '/'}: {a!r} vs {b!r}"]
    if isinstance(a, int) and isinstance(b, int):
        return [] if a == b else [f"{path or '/'}: {a} vs {b}"]
    if isinstance(a, float) and isinstance(b, float):
        if math.isnan(a) and math.isnan(b):
            return []
        if not (math.isfinite(a) and math.isfinite(b)):
            return [] if a == b else [f"{path or '/'}: {a!r} vs {b!r} (non-finite: exact)"]
        if key in EXACT_FLOAT_KEYS:
            return [] if a == b else [f"{path or '/'}: {a!r} vs {b!r} (exact)"]
        if a == b or abs(a - b) <= REL_TOL * max(abs(a), abs(b)):
            return []
        return [f"{path or '/'}: {a!r} vs {b!r}"]
    if isinstance(a, dict) and isinstance(b, dict):
        if list(a) != list(b):
            return [f"{path or '/'}: keys {list(a)} vs {list(b)}"]
        return [d for k in a for d in diff_results(a[k], b[k], f"{path}/{k}")]
    if isinstance(a, list) and isinstance(b, list):
        if len(a) != len(b):
            return [f"{path or '/'}: length {len(a)} vs {len(b)}"]
        return [d for i in range(len(a)) for d in diff_results(a[i], b[i], f"{path}/{i}")]
    return [f"{path or '/'}: type {type(a).__name__} vs {type(b).__name__}"]


def run_child(script, pkg_dir, side, idx, gates, quick, delay):
    fd, path = tempfile.mkstemp(suffix=".json", prefix="speed_gate_")
    os.close(fd)
    env = dict(os.environ)
    env["SPEED_GATE_CHILD_DELAY"] = str(delay if side == "candidate" else 0)
    cmd = [sys.executable, "-I", script, "--child", pkg_dir, side, str(idx), ",".join(gates),
           "1" if quick else "0", path]
    subprocess.run(cmd, check=True, env=env)
    with open(path) as f:
        data = json.load(f)
    os.remove(path)
    return data


def alternate(script, base, cand, gates, quick, delay, n_pairs):
    runs = {"baseline": [], "candidate": []}
    for i in range(1, n_pairs + 1):
        runs["baseline"].append(run_child(script, base, "baseline", i, gates, quick, delay))
        runs["candidate"].append(run_child(script, cand, "candidate", i, gates, quick, delay))
    return runs


def summarize(runs):
    """{(gate, variant, fn): {"base": min time, "cand": min time, "base_run": ..., results}}."""
    table = {}
    for side, key in (("baseline", "base"), ("candidate", "cand")):
        for proc in runs[side]:
            for c in proc["calls"]:
                k = (c["gate"], c["variant"], c["fn"])
                e = table.setdefault(k, {"base": math.inf, "cand": math.inf, "base_run": math.inf})
                e[key] = min(e[key], c["time"])
                if key == "base":
                    e["base_run"] = min(e["base_run"], c["run_time"])
                if key + "_result" in e:  # every process on a side must give the same results
                    e.setdefault("within_side", []).extend(
                        f"{side} processes differ: {d}" for d in diff_results(e[key + "_result"], c["result"])
                        + diff_results(e[key + "_meta"], c["meta"]))
                e.setdefault(key + "_result", c["result"])
                e.setdefault(key + "_meta", c["meta"])
                e["r"] = c["r"]
    return table


def fmt_t(s):
    return f"{s * 1e3:10.3f} ms"


def short(obj, n=160):
    s = json.dumps(obj)
    if len(s) > n:
        s = s[:n] + f"... [{len(s)} chars, sha256 {hashlib.sha256(s.encode()).hexdigest()[:12]}]"
    return s


def evaluate(table, quick):
    """Print one line per gated call and one verdict line per gate; return the set of failing gates."""
    failing = set()
    by_gate = {}
    for (gate, variant, fn), e in table.items():
        by_gate.setdefault(gate, []).append((variant, fn, e))
    for gate in by_gate:
        gate_ok = True
        for variant, fn, e in by_gate[gate]:
            limit, cls = limit_for(gate, variant, fn)
            ratio = e["cand"] / e["base"] if e["base"] > 0 else math.inf
            diffs = diff_results(e["base_result"], e["cand_result"])
            diffs += [f"meta{d}" for d in diff_results(e["base_meta"], e["cand_meta"])]
            diffs += e.get("within_side", [])
            ok_time = ratio <= limit
            floor_ok = quick or e["base_run"] >= MIN_BASELINE_RUN_S
            ok = ok_time and floor_ok and not diffs
            gate_ok &= ok
            flag = "" if quick or e["base_run"] >= MIN_BASELINE_RUN_S else "  [baseline run < 10 ms: raise r in REPEATS; counts as FAIL]"
            print(f"{gate:3s} {variant:11s} {fn:19s} r={e['r']:<5d} base {fmt_t(e['base'])}  cand "
                  f"{fmt_t(e['cand'])}  ratio {ratio:6.3f}  limit {limit:.1f} ({cls})  "
                  f"results {'match' if not diffs else 'DIFFER'}  {'PASS' if ok else 'FAIL'}{flag}")
            for d in diffs[:10]:
                print(f"      result difference: {d}")
        print(f"{gate}: {'PASS' if gate_ok else 'FAIL'}")
        if not gate_ok:
            failing.add(gate)
    return failing


def report_only(table):
    for (gate, variant, fn), e in table.items():
        ratio = e["cand"] / e["base"] if e["base"] > 0 else math.inf
        same = not diff_results(e["base_result"], e["cand_result"])
        print(f"{gate:8s} {variant:18s} {fn:19s} base {fmt_t(e['base'])}  cand {fmt_t(e['cand'])}  "
              f"ratio {ratio:6.3f}  results {'same' if same else 'differ'}")
        print(f"      baseline:  {short(e['base_result'])}")
        if not same:
            print(f"      candidate: {short(e['cand_result'])}")


def main():
    sys.stdout.reconfigure(line_buffering=True)
    if len(sys.argv) > 1 and sys.argv[1] == "--child":
        _, _, pkg_dir, side, idx, gates, quick, out_path = sys.argv
        child_main(pkg_dir, side, idx, [g for g in gates.split(",") if g], quick == "1", out_path)
        return 0
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("baseline_dir")
    ap.add_argument("candidate_dir")
    ap.add_argument("--report-only", action="store_true")
    ap.add_argument("--gates", default=None, action="append", help="comma-separated, e.g. G1,G2 (default: all)")
    ap.add_argument("--quick", action="store_true", help="smoke test only: r = 1, N = 1, no warm-up")
    args = ap.parse_args()
    base = os.path.abspath(args.baseline_dir)
    cand = os.path.abspath(args.candidate_dir)
    default = ALL_GATES + (EXTRAS if args.report_only else [])
    if args.gates is not None and len(args.gates) > 1:
        ap.error("--gates given more than once")
    gates = default if args.gates is None else [g.strip() for g in args.gates[0].split(",") if g.strip()]
    if len(set(gates)) != len(gates):
        ap.error("a gate is named twice in --gates")
    if "G0" in gates:
        print("G0 is R-only (8.7.6); skipped in the Python script.")
        gates = [g for g in gates if g != "G0"]
    if not gates:
        ap.error("no gates to run")
    pin = baseline_fingerprint(base)
    if not args.report_only and pin != BASELINE_FINGERPRINT:  # gates bind only against the pinned baseline
        ap.error(f"baseline_dir is not the pinned baseline {BASELINE_COMMIT} (fingerprint {pin[:16]}, "
                 f"expected {BASELINE_FINGERPRINT[:16]}); export it with `git archive {BASELINE_COMMIT}`")
    if (not args.report_only and baseline_fingerprint(cand) == BASELINE_FINGERPRINT
            and os.environ.get("SPEED_GATE_SELFTEST") != "1"):
        ap.error("candidate_dir is the baseline itself; set SPEED_GATE_SELFTEST=1 for the self-test")
    for g in gates:
        if g not in ALL_GATES + EXTRAS:
            ap.error(f"unknown gate {g}")
        if g in EXTRAS and not args.report_only:
            ap.error(f"{g} runs only with --report-only")
    try:
        delay = float(os.environ.get("SPEED_GATE_SELFTEST_DELAY", "0") or 0)
    except ValueError:
        delay = math.nan
    if not (math.isfinite(delay) and delay >= 0):
        ap.error("SPEED_GATE_SELFTEST_DELAY must be a finite number of seconds >= 0")
    script = os.path.abspath(__file__)
    print(f"speed_gate.py: baseline {base}\n               candidate {cand}\n"
          f"               gates {','.join(gates)}{'  [QUICK: smoke test, times meaningless]' if args.quick else ''}"
          f"{'  [REPORT-ONLY]' if args.report_only else ''}")
    if delay:
        print(f"SELF-TEST: candidate processes sleep {delay} s in every timed call")
    if args.report_only:
        runs = alternate(script, base, cand, gates, args.quick, delay, 1)
        report_only(summarize(runs))
        return 0
    print("Alternation 1 (old, new, old, new, old, new):")
    failing = evaluate(summarize(alternate(script, base, cand, gates, args.quick, delay, 3)), args.quick)
    if failing and not args.quick:  # a smoke test never reruns
        rerun = [g for g in gates if g in failing]
        print(f"Rerun of the whole alternation for failing gate(s) {','.join(rerun)}:")
        failing2 = evaluate(summarize(alternate(script, base, cand, rerun, args.quick, delay, 3)), args.quick)
        failed = [g for g in rerun if g in failing2]
        for g in rerun:
            print(f"{g}: first FAIL, rerun {'FAIL' if g in failing2 else 'PASS'} -> "
                  f"{'FAIL' if g in failing2 else 'PASS'}")
    else:
        failed = [g for g in gates if g in failing]  # empty unless a smoke test saw a failure
    if args.quick:
        print(f"RESULT: SMOKE TEST ONLY (no verdict; {'would FAIL ' + ','.join(failed) if failed else 'ran end to end'})")
        return 0
    print(f"RESULT: {'FAIL (' + ','.join(failed) + ')' if failed else 'PASS'}")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
