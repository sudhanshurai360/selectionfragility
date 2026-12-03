"""User-facing loop limits (8.7.6, G1-G4 1.5 / 2.0): winner_stability with today's pooled_winner against a prototype
exact weighted mean (S(w) once per call; "hybrid" keeps validation, "hybrid+H5" skips it). Unweighted random
normal panels (seed 3). Prototype from the 2026-11-20 measurement (probe_py2.py + npfsum.fsum_np, inlined).
Usage: python3 gate_loops.py <python package src dir, e.g. a git archive of ca02a7d>/src"""
import os
import sys, time, math, importlib
import numpy as np
sys.path.insert(0, sys.argv[1])
F = importlib.import_module("selection_fragility.fragility")
print("package:", os.path.relpath(F.__file__, os.path.dirname(sys.argv[1].rstrip("/"))))
# --- inlined from npfsum.py (prototype exact sum, extraction branch) ---
import math, time, numpy as np
def pow2ceil_exp(m):                 # smallest e with 2^e >= m, m > 0 finite
    f, e = math.frexp(m)
    return e - 1 if f == 0.5 else e
def fsum_np(p):
    p = np.array(p, dtype=float)     # copy
    n = p.size
    if n == 0: return 0.0
    M = (n + 1).bit_length()         # ceil(log2(n+2))
    taus = []
    while True:
        mu = float(np.max(np.abs(p)))
        if mu == 0.0: break
        sigma = math.ldexp(1.0, M + pow2ceil_exp(mu))
        q = (sigma + p) - sigma
        p = p - q
        taus.append(float(np.add.reduce(q)))   # exact by construction, any order
    return math.fsum(taus) + 0.0
# ---
def S(x):  # hybrid; identical bits either way
    return math.fsum(x.tolist()) + 0.0 if x.size < 256 else fsum_np(x)
def tmin(f, n):
    best = 1e9
    for _ in range(n):
        t0 = time.perf_counter(); f(); best = min(best, time.perf_counter() - t0)
    return best
FLOOR = F._MARGIN_REL_FLOOR
def pw_fast(L, w):
    sw = S(w); means = {m: S(L[m] * w) / sw for m in L}
    best_m = min(sorted(means), key=lambda m: means[m]); best = means[best_m]
    return min(m for m in L if means[m] - best <= FLOOR * (abs(means[best_m]) + abs(means[m])) / 2.0)
def pw_valid(L, w):
    L, w = F._unwrap_panel(L, w); L = F._as_loss_dict(L); T = F._validate_losses(L, w)
    w = np.ones(T) if w is None else np.asarray(w, float)
    return pw_fast({m: np.asarray(L[m], float) for m in L}, w)
orig = F.pooled_winner
for K, T, nb in [(2, 12, 2000), (5, 200, 2000), (10, 5000, 200), (10, 60000, 50)]:
    rs = np.random.RandomState(3); L = {f"m{k}": rs.normal(1 + k / 100, 1, T) for k in range(K)}
    out = []
    for name, pw in [("today", orig), ("hybrid", pw_valid), ("hybrid+H5", pw_fast)]:
        F.pooled_winner = pw
        out.append((name, tmin(lambda: F.winner_stability(L, n_boot=nb), 5), F.winner_stability(L, n_boot=nb)[0]))
    F.pooled_winner = orig
    print(f"K={K} T={T} n_boot={nb}: " + "; ".join(f"{n} {t:.3f}s ({t/out[0][1]:.2f}x, {s:.4f})" for n, t, s in out))
print("load:", os.getloadavg())
