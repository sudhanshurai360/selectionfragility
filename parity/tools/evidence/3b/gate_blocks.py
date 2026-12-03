"""Building-block limits (8.7.6, G1-G5 3.0 / 5.0): public pooled_winner, today's code against a prototype
with a K-row exact sum (math.fsum per row below 256 periods, the extraction above), validation kept.
Pinned unweighted data. Prototype from the 2026-11-20 measurement (pw_small.py + matfsum.fsum_rows).
Usage: python3 gate_blocks.py <python package src dir, e.g. a git archive of ca02a7d>/src"""
import math, os, sys, time, importlib
import numpy as np
sys.path.insert(0, sys.argv[1])
F = importlib.import_module("selection_fragility.fragility")
print("package:", os.path.relpath(F.__file__, os.path.dirname(sys.argv[1].rstrip("/"))))
FLOOR = F._MARGIN_REL_FLOOR


def fsum_rows(P):
    """Exact (correctly rounded) sum of each row of a 2-D float array; same bits as math.fsum per row."""
    P = np.array(P, dtype=float); K, n = P.shape
    out_parts = [[] for _ in range(K)]
    if n == 0: return np.zeros(K)
    M = (n + 1).bit_length()
    while True:
        mu = np.max(np.abs(P), axis=1)
        live = mu > 0
        if not live.any(): break
        f, e = np.frexp(np.where(live, mu, 1.0))
        e = np.where(f == 0.5, e - 1, e)                 # ceil(log2 mu)
        sigma = np.where(live, np.ldexp(1.0, (M + e).astype(np.int64)), 0.0)[:, None]
        q = (sigma + P) - sigma
        P = P - q
        t = np.add.reduce(q, axis=1)
        for i in np.nonzero(live)[0]: out_parts[i].append(float(t[i]))
    return np.array([math.fsum(p) + 0.0 for p in out_parts])


def tmin(f, r, reps=7):
    best = 1e9
    for _ in range(reps):
        t0 = time.perf_counter()
        for _ in range(r): f()
        best = min(best, (time.perf_counter() - t0) / r)
    return best


def S_rows(X):
    return np.array([math.fsum(r) + 0.0 for r in X.tolist()]) if X.shape[1] < 256 else fsum_rows(X)


def pw(L, w=None):
    L, w = F._unwrap_panel(L, w); L = F._as_loss_dict(L); T = F._validate_losses(L, w)
    w = np.ones(T) if w is None else np.asarray(w, float)
    names = list(L); sums = S_rows(np.vstack([np.vstack([np.asarray(L[m], float) for m in names]) * w, w[None, :]]))
    means = dict(zip(names, sums[:-1] / sums[-1]))
    best_m = min(sorted(means), key=lambda m: means[m]); best = means[best_m]
    return min(m for m in L if means[m] - best <= FLOOR * (abs(means[best_m]) + abs(means[m])) / 2.0)


for K, T in [(2, 12), (5, 200), (10, 5000), (10, 60000)]:
    t = np.arange(1, T + 1); L = {f"m{k}": 1 + k / 100 + ((7919 * t + 104729 * k) % 1009) / 1009 - 0.5 for k in range(1, K + 1)}
    assert F.pooled_winner(L) == pw(L)
    r = max(3, 20000 // T); a = tmin(lambda: F.pooled_winner(L), r); b = tmin(lambda: pw(L), r)
    print(f"Py public pooled_winner K={K} T={T}: today {a*1e6:.0f}us, exact {b*1e6:.0f}us ({b/a:.2f}x)", flush=True)
print("load:", os.getloadavg())
