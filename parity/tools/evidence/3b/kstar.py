"""Usage as a script: python3 kstar.py <python package src dir>. G5 decision_breakdown limit (8.7.6).
8.7.0 k* with exact suffix sums: bisection vs estimate-then-verify; S = rex (today's plan) or ee."""
import sys, math, time, importlib, numpy as np
sys.path.insert(0, sys.argv[1])  # package src dir from the command line
import gge
F = importlib.import_module("selection_fragility.fragility")
FLOOR = 1e-12
NS = [0]


def scale_w(w):
    e = math.frexp(float(np.max(w)))[1]
    return w * float.fromhex(f"0x1p{1 - e}")


def kstar(la, lb, w, S, search):
    u = scale_w(np.asarray(w, float)); T = len(u)
    c = u * (lb - la); M = S(c)
    scale = (S(np.abs(la)) / T + S(np.abs(lb)) / T) / 2; wscale = S(u) / T
    if M <= 0 or M / T <= (FLOOR * scale) * wscale:
        return 0, []
    order = np.argsort(-c, kind="stable"); cs = c[order]
    P = int(np.count_nonzero(cs > 0)); tau = ((FLOOR * scale) * T) * wscale

    def R(j):
        NS[0] += 1
        return S(cs[j:])
    if search == "bisect":
        lo, hi = 1, P
    else:  # estimate-then-verify: rounded suffix sums locate j0, exact sums confirm; gallop if wrong
        est = np.cumsum(cs[::-1])[::-1]                     # est[j] ~ R_j (hint only, never a result)
        j0 = int(np.searchsorted(-est[1:P + 1], -tau, side="left")) + 1
        j0 = min(max(j0, 1), P)
        if R(j0) <= tau:
            hi = j0; step = 1; lo = 1
            while hi > 1:
                cand = max(1, hi - step)
                if R(cand) <= tau:
                    hi = cand; step *= 2
                else:
                    lo = cand + 1; break
            if hi == 1: lo = 1
        else:
            lo = j0 + 1; step = 1; hi = P
            while lo < P:
                cand = min(P, lo + step - 1)
                if R(cand) <= tau:
                    hi = cand; break
                lo = cand + 1; step *= 2
    while lo < hi:
        mid = (lo + hi) // 2
        if R(mid) <= tau: hi = mid
        else: lo = mid + 1
    return lo, order[:lo].tolist()


def brute(la, lb, w):
    """Oracle: every R_j by math.fsum, linear scan."""
    S = lambda x: math.fsum(np.asarray(x).tolist()) + 0.0
    u = scale_w(np.asarray(w, float)); T = len(u); c = u * (lb - la); M = S(c)
    scale = (S(np.abs(la)) / T + S(np.abs(lb)) / T) / 2; wscale = S(u) / T
    if M <= 0 or M / T <= (FLOOR * scale) * wscale: return 0, []
    order = np.argsort(-c, kind="stable"); cs = c[order]; P = int(np.count_nonzero(cs > 0))
    tau = ((FLOOR * scale) * T) * wscale
    for j in range(1, P + 1):
        if S(cs[j:]) <= tau: return j, order[:j].tolist()


if __name__ == "__main__":
    rng = np.random.default_rng(4); bad = 0; N = 0
    for it in range(1500):
        T = int(rng.integers(2, 400)); kind = it % 5
        la = np.round(rng.uniform(0, 3, T), 1)
        lb = la + np.where(rng.random(T) < .5, rng.normal(0.05, .3, T), 0.0)
        if kind == 1: lb = la + np.round(rng.normal(0.02, .3, T), 1)                 # many ties
        if kind == 2: la = la * 10.0 ** rng.uniform(-100, 100, T); lb = la * (1 + rng.normal(0.01, .2, T))
        w = [np.ones(T), 0.99 ** (T - np.arange(1, T + 1)), 0.9 ** (T - np.arange(1, T + 1)),
             10.0 ** rng.uniform(-300, 100, T), 1 + (np.arange(T) % 7) / 7][kind]
        o = brute(la, lb, w)
        for S in (gge.xsum_rex, lambda x: gge.xsum_ee(x, small=0)):
            for s in ("bisect", "verify"):
                N += 1; r = kstar(la, lb, w, S, s); bad += (r[0] != o[0] or r[1] != o[1])
    print(f"k* vs brute-force fsum oracle: {N} runs, mismatches {bad}")

    def panel(K, T):
        t = np.arange(1, T + 1)
        return {f"m{k}": 1 + k / 100 + ((7919 * t + 104729 * k) % 1009) / 1009 - 0.5 for k in range(1, K + 1)}
    for T in (5000, 60000):
        for shape in ("unit", "typical", "decay"):
            L = panel(10, T); t = np.arange(1, T + 1)
            w = {"unit": np.ones(T), "typical": 1 + (t % 7) / 7, "decay": 0.99 ** (T - t)}[shape]
            a = F.pooled_winner(L, w)
            t0 = time.perf_counter(); r0 = F.decision_breakdown(L, w, a=a); today = time.perf_counter() - t0
            out = {}
            for snm, S in (("rex", gge.xsum_rex), ("ee", gge.xsum_ee)):
                for s in ("bisect", "verify"):
                    NS[0] = 0; best = 1e9
                    for _ in range(3):
                        NS[0] = 0; t0 = time.perf_counter()
                        ks = [kstar(L[a], L[m], w, S, s) for m in L if m != a]
                        best = min(best, time.perf_counter() - t0)
                    out[(snm, s)] = (best, NS[0] / 9, min(k[0] for k in ks), ks)
            ref = out[("rex", "bisect")][3]
            assert all(v[3] == ref for v in out.values())
            print(f"T={T} {shape:7s} decision_breakdown today {today*1e3:7.1f}ms k*={r0[0]} (proto min k*={out[('ee','verify')][2]}) | " +
                  " | ".join(f"{a}+{b} {v[0]*1e3:7.1f}ms ({v[0]/today:4.1f}x, {v[1]:.1f} sums/opp)" for (a, b), v in out.items()), flush=True)
    print("load:", __import__("os").getloadavg())
