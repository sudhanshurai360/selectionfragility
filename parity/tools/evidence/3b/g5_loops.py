"""G5 limits (8.7.6): winner_stability-like and pivot_agreement-like loops at T = 5,000 and 60,000, typical and
0.99^(T-t) weights; today's code against the plan without early exit (rex) and with the certified early exit (ee).
Usage: python3 g5_loops.py <python package src dir, e.g. a git archive of ca02a7d>/src"""
import os
import sys, time, math, importlib, numpy as np
sys.path.insert(0, sys.argv[1])  # package src dir from the command line
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import gge, kstar as KS
F = importlib.import_module("selection_fragility.fragility"); PV = importlib.import_module("selection_fragility.pivot")
from bench_py import panel, wts, scale_w, winner, core_rows


def db_core(S, search):
    def f(L, w):
        a = core_rows(S)(L, w)
        ks = [KS.kstar(L[a], L[m], w, S, search) for m in L if m != a]
        return a, min(k[0] for k in ks)
    return f


def best_of(fn, reps=3):
    fn(); b = 1e9
    for _ in range(reps):
        t0 = time.perf_counter(); r = fn(); b = min(b, time.perf_counter() - t0)
    return b, r


for T, NB, NP in ((5000, 50, 10), (60000, 10, 3)):
    for shape in ("typical", "decay"):
        L = panel(10, T); w = wts(T, shape); blk = max(1, round(T ** (1 / 3)))
        rng = np.random.default_rng(1); idxs = [F._block_resample_idx(T, blk, rng, circular=True) for _ in range(NB)]
        subs = [np.sort(rng.choice(T, size=round(0.8 * T), replace=False)) for _ in range(NP)]
        ws = {"today": F.pooled_winner, "plan(rex)": core_rows(gge.xsum_rex), "ee": core_rows(gge.xsum_ee)}
        res = {}
        for nm, f in ws.items():
            res[nm] = best_of(lambda: [f({m: v[i] for m, v in L.items()}, w[i]) for i in idxs])
        assert res["today"][1] == res["ee"][1] == res["plan(rex)"][1]
        b = res["today"][0] / NB
        print(f"PY winner_stability-like T={T} {shape:7s}: " + " | ".join(f"{k} {v[0]/NB*1e3:6.2f}ms/res x2000={v[0]/NB*2000:6.1f}s ({v[0]/NB/b:4.2f}x)" for k, v in res.items()), flush=True)
        pv = {"today": lambda Ls, ws_: PV._champ_opp_contributions(Ls, ws_), "plan(rex+bisect)": db_core(gge.xsum_rex, "bisect"),
              "ee+verify": db_core(gge.xsum_ee, "verify")}
        res = {}
        for nm, f in pv.items():
            res[nm] = best_of(lambda: [f({m: v[i] for m, v in L.items()}, w[i]) for i in subs], 2 if T > 10000 else 3)
        b = res["today"][0] / NP
        print(f"PY pivot-like          T={T} {shape:7s}: " + " | ".join(f"{k} {v[0]/NP*1e3:7.1f}ms/sub x200={v[0]/NP*200:6.1f}s ({v[0]/NP/b:4.2f}x)" for k, v in res.items()), flush=True)
print("load:", os.getloadavg())
