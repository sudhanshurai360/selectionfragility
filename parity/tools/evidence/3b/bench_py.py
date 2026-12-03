import sys, time, math, importlib, numpy as np
sys.path.insert(0, sys.argv[1])  # package src dir from the command line
import gge
F = importlib.import_module("selection_fragility.fragility")
if __name__ == "__main__": Ts = [int(v) for v in sys.argv[1].split(",")]; NB = int(sys.argv[2])


def panel(K, T):
    t = np.arange(1, T + 1)
    return {f"m{k}": 1 + k / 100 + ((7919 * t + 104729 * k) % 1009) / 1009 - 0.5 for k in range(1, K + 1)}


def wts(T, shape):
    t = np.arange(1, T + 1)
    return 1 + (t % 7) / 7 if shape == "typical" else 0.99 ** (T - t)


def scale_w(w):
    e = math.frexp(float(np.max(w)))[1]
    return w * float.fromhex(f"0x1p{1 - e}")


def winner(names, means):
    best_m = min(sorted(names), key=lambda m: means[m]); best = means[best_m]
    return min(m for m in names if means[m] - best <= (1e-12 * (abs(means[best_m]) + abs(means[m]))) / 2.0)


def core_rows(S):
    def f(L, w):
        u = scale_w(w); su = S(u)
        return winner(list(L), {m: S(L[m] * u) / su for m in L})
    return f


def core_K(SR):
    def f(L, w):
        u = scale_w(w); names = list(L)
        s = SR(np.vstack([np.vstack([L[m] for m in names]) * u, u]))
        return winner(names, dict(zip(names, s[:-1] / s[-1])))
    return f


cores = {"today": F.pooled_winner, "fsum_rows": core_rows(lambda x: math.fsum(x.tolist()) + 0.0),
         "rex_rows": core_rows(gge.xsum_rex), "rex_K": core_K(gge.xsum_rows_rex),
         "ee_rows": core_rows(gge.xsum_ee), "ee_K": core_K(gge.xsum_rows_ee),
         "hyb3_rows": core_rows(lambda x: gge.xsum_hybrid(x, 3)), "gge_rows": core_rows(gge.xsum_gge), "gge_K": core_K(gge.xsum_rows_gge)}


def tmin(f, r, reps=5):
    best = 1e9
    for _ in range(reps):
        t0 = time.perf_counter()
        for _ in range(r): f()
        best = min(best, (time.perf_counter() - t0) / r)
    return best


for T in (Ts if __name__ == "__main__" else []):
    for shape in ("typical", "decay"):
        L = panel(10, T); w = wts(T, shape); blk = max(1, round(T ** (1 / 3)))
        x = L["m1"] * w; X = np.vstack([np.vstack(list(L.values())) * w, w])
        ref = math.fsum(x.tolist()) + 0.0
        cnt = {}
        for nm, f in [("rex", gge.xsum_rex), ("ee", gge.xsum_ee), ("gge", gge.xsum_gge)]:
            gge.PASSES[0] = 0; assert f(x).hex() == ref.hex(); cnt[nm] = gge.PASSES[0]
        r = 200 if T <= 5000 else 30
        ts = {"np.average": tmin(lambda: np.average(L["m1"], weights=w), r), "fsum(list)": tmin(lambda: math.fsum(x.tolist()), r),
              "rex": tmin(lambda: gge.xsum_rex(x), r), "ee": tmin(lambda: gge.xsum_ee(x), r), "hyb3": tmin(lambda: gge.xsum_hybrid(x, 3), r),
              "gge": tmin(lambda: gge.xsum_gge(x), r), "rex_K11": tmin(lambda: gge.xsum_rows_rex(X), r // 5 + 1),
              "ee_K11": tmin(lambda: gge.xsum_rows_ee(X), r // 5 + 1), "gge_K11": tmin(lambda: gge.xsum_rows_gge(X), r // 5 + 1)}
        print(f"T={T} {shape:7s} single sum (passes rex {cnt['rex']}, ee {cnt['ee']}, gge {cnt['gge']}): " +
              ", ".join(f"{k} {v*1e3:.3f}ms" for k, v in ts.items()), flush=True)
        base = None
        for nm, f in cores.items():
            nb = NB if not (nm.startswith("rex") and shape == "decay" and T > 10000) else max(5, NB // 4)
            rng = np.random.default_rng(1); best = 1e9
            for rep in range(3):
                rng = np.random.default_rng(1); wins = []
                t0 = time.perf_counter()
                for _ in range(nb):
                    idx = F._block_resample_idx(T, blk, rng, circular=True)
                    wins.append(f({m: v[idx] for m, v in L.items()}, w[idx]))
                best = min(best, (time.perf_counter() - t0) / nb)
            if base is None: base = best; wins0 = wins
            same = wins[:len(wins0)] == wins0[:len(wins)]
            print(f"   loop {nm:10s} {best*1e3:7.2f} ms/resample (x2000 = {best*2000:6.1f}s) ratio {best/base:5.2f} same-winners={same}", flush=True)
