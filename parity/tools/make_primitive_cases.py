"""Write parity/fixtures/primitives.json (PARITY.md 8.7.5).

Expected values come from primitives_reference (exact rational S, 8.1's formulas in IEEE double, k* by a linear
scan of exactly rounded remainders); the package is never imported. The generator refuses to write unless the
unmutated normative model reproduces every record, every mutant of 8.7.5 fails on at least 10 records, the
file is under 15,000,000 bytes, and NumPy is the version pinned in requirements-parity.txt. Deterministic
under that pin: a fixed seed gives a byte-identical file (NumPy's Generator.uniform changed its last bit
between 1.26 and 2.x, which moves some inputs; tests/test_primitives.py regenerates and compares).

Usage: python make_primitive_cases.py [out_path]
Importable (build_fixtures.py): the reference primitives are re-exported below; nothing runs on import.
"""
import json
import math
import os
import sys
from collections import Counter, defaultdict
from fractions import Fraction

import numpy as np

import primitives_reference as R
from primitives_reference import (FLOOR, S, frexp_e, pow2, scale_weights, mean, var, median,  # noqa: F401
                                  wmean, kstar, kstar_parts, ceil_log2)

SEED = 20261121
MAX_BYTES = 15_000_000
MIN_KILLS = 10
DMAX = sys.float_info.max
H = float.hex


def p2(k):
    return pow2(int(k))


def build(seed=SEED):
    rng = np.random.default_rng(seed)
    records = []
    pool = []  # (family, x) finite vectors reused for mean / var / median / wmean

    def hx(v):
        return H(float(v))

    def add(kind, family, inputs, expected):
        records.append({"kind": kind, "family": family, "inputs": inputs, "expected": expected})

    def add_sum(family, x, reuse=True):
        x = [float(v) for v in x]
        add("sum", family, {"x": [hx(v) for v in x]}, {"s": hx(S(x))})
        if reuse and all(math.isfinite(v) for v in x) and 1 <= len(x) <= 400:
            pool.append((family, x))

    def rand_mant(k=53):
        return 1 + math.floor(rng.random() * 2 ** (k - 1)) / 2 ** (k - 1)

    def with_mut(mut, fn, *a):
        R.MUT.clear()
        R.MUT.update(mut)
        try:
            return fn(*a)
        except Exception:
            return "raised"
        finally:
            R.MUT.clear()

    MT = R.mutant_table()

    # ------------------------------------------------ sum: cancellation
    for _ in range(40):
        n = int(rng.integers(2, 200))
        base = rng.normal(size=n) * np.exp2(rng.integers(-30, 30, size=n).astype(float))
        x = np.concatenate([base, -base, rng.normal(size=int(rng.integers(0, 4))) * 1e-20])
        x = x * rng.choice([1.0, 1e-200, 1e200])
        rng.shuffle(x)
        add_sum("cancellation", x)
    for big in (1e300, 1e100, p2(60), DMAX):  # the inline test's identical(.xsum(c(big, 10, -big)), 10)
        add_sum("cancellation", [big, 10.0, -big])
    add_sum("empty", [], reuse=False)
    for _ in range(30):
        n = int(rng.integers(3, 400))
        a = rng.normal(size=n) * 1e15
        x = np.concatenate([a, -a * (1 + rng.normal(size=n) * 1e-15)])
        rng.shuffle(x)
        add_sum("cancellation", x)

    # ------------------------------------------------ sum: full exponent range (incl. max >= 2^1023)
    for _ in range(70):
        n = int(rng.integers(1, 300))
        ex = rng.integers(-1074, 1000, size=n).astype(float)
        add_sum("exponent_range", rng.normal(size=n) * np.exp2(np.clip(ex, -1074, 1000)))
    for _ in range(40):
        n = int(rng.integers(2, 300))
        x = rng.uniform(-1, 1, size=n) * DMAX
        x[0] = p2(1023) * rand_mant() if rng.random() < 0.8 else p2(1023)
        if rng.random() < 0.5:
            x = np.abs(x)
        add_sum("exponent_range", x)
    for x in ([DMAX, DMAX], [DMAX, -DMAX, 1.0], [-DMAX] * 5, [DMAX], [p2(1023)], [math.nextafter(p2(1023), 0)],
              [math.nextafter(p2(1023), 0), math.nextafter(p2(1023), 0)], [p2(1023), p2(1023), -DMAX]):
        add_sum("exponent_range", x)

    # ------------------------------------------------ sum: half-ulp and three-term ties
    for i in range(40):
        a = rand_mant() * p2(int(rng.integers(-1000, 1000)))
        s = 1 if i % 2 == 0 else -1
        add_sum("half_ulp_ties", [a, math.ulp(a) / 2, s * math.ulp(a) / 2 * p2(-70)])
    for _ in range(60):
        a = rand_mant() * p2(int(rng.integers(-900, 900)))
        if rng.random() < 0.5:
            a = -a
        x = [a, float(rng.choice([-1, 1])) * math.ulp(a) / 2]
        for _ in range(int(rng.integers(0, 6))):
            d = math.ulp(a) * p2(-int(rng.integers(5, 40)))
            x += [d, -d]
        rng.shuffle(x)
        add_sum("half_ulp_ties", x)

    # ------------------------------------------------ sum: subnormals, signed zeros, exact zeros, lengths
    for _ in range(60):
        n = int(rng.integers(1, 400))
        x = rng.integers(-2 ** 52, 2 ** 52, size=n).astype(float) * p2(-1074)
        if rng.random() < 0.4:
            x[: n // 2] = rng.normal(size=n // 2) * p2(-1000)
        add_sum("subnormal", x)
    for n in [1, 2, 3, 4, 5, 7, 8, 16, 255, 256, 257, 300]:
        add_sum("signed_zero", [-0.0] * n)
    for _ in range(10):
        add_sum("signed_zero", list(rng.choice([-0.0, 0.0], size=int(rng.integers(2, 30)))))
    for x in ([-0.0, 1.0, -1.0], [1.0, -1.0, -0.0], [-0.0, p2(-1074), -p2(-1074)]):
        add_sum("signed_zero", x)
    for _ in range(30):
        n = int(rng.integers(1, 300))
        a = rng.normal(size=n) * np.exp2(rng.integers(-500, 500, size=n).astype(float))
        x = np.concatenate([a, -a])
        rng.shuffle(x)
        add_sum("exact_zero", x)
    for n in [254, 255, 256, 257, 258] + [2 ** k + d for k in range(1, 12) for d in (-1, 0, 1)]:
        add_sum("lengths", rng.normal(size=n) * np.exp2(rng.integers(-60, 60, size=n).astype(float)))

    # ------------------------------------------------ sum: rescale trigger a + b = 1021..1024
    for target in (1021, 1022, 1023, 1024):
        for n in (1, 2, 3, 6, 14, 30, 254, 300, 510, 1000):
            b = target - (n + 1).bit_length()
            m = min(p2(b - 1) * rand_mant(), DMAX)
            x = list(rng.uniform(-1, 1, size=n) * m)
            x[0] = m
            add_sum("rescale_trigger", x)
        for n in (3, 5, 20, 300):
            b = target - (n + 1).bit_length()
            m = min(p2(b - 1) * rand_mant(), DMAX)
            tiny = list(rng.uniform(0.5, 1, size=n - 2) * np.exp2(rng.integers(-1000, -958, size=n - 2).astype(float)))
            add_sum("rescale_trigger", [m, -m] + tiny)
        for n in (2, 6, 254):  # exact powers of two at the boundary (b = e - 1 branch)
            b = target - (n + 1).bit_length()
            if b <= 1023:
                add_sum("rescale_trigger", [p2(b)] + [p2(b - 60)] * (n - 1))

    # ------------------------------------------------ sum: non-finite (8.1 order; NA is R-native only)
    for x in ([math.nan], [1.0, math.nan, math.inf], [math.inf, -math.inf], [math.inf, -math.inf, math.nan],
              [math.inf, 1.0], [-math.inf, 2.0, -math.inf], [1.0, math.inf, -1e308, math.inf],
              [math.nan, math.inf, -math.inf], [0.0, -math.inf], [math.nan] * 3):
        add_sum("non_finite", x, reuse=False)

    # ------------------------------------------------ sum: certified exit, planted midpoints (n = 300)
    for _ in range(40):
        A = rand_mant() * p2(int(rng.integers(-20, 60)))
        x = [A, float(rng.choice([-1, 1])) * math.ulp(A) / 2]
        d0 = math.ulp(A) * p2(-int(rng.integers(2, 10)))
        r = float(rng.uniform(0.3, 0.95))
        while len(x) < 299:
            x += [d0, -d0]
            d0 = d0 * r
            if d0 < p2(-1000):
                d0 = math.ulp(A) * p2(-int(rng.integers(2, 10)))
        x = x[:299]
        x.append(float(rng.choice([1.0, -1.0, 0.0])) * p2(int(rng.integers(-1074, -900))))
        add_sum("cert_exit_midpoint", list(rng.permutation(np.array(x))), reuse=False)
    A = p2(60) * (1 + p2(-52))
    dd = p2(-40)
    add_sum("cert_exit_midpoint", [A, math.ulp(A) / 2, -48 * dd] + [dd] * 59, reuse=False)

    # ------------------------------------------------ sum: certified exit, same-sign remainders at n = 2^Mx - 2
    # [pads] + [big] + [v] * (m - 1), n = 2^Mx - 2 elements. big is a multiple of the first (non-pad) pass's
    # grid g = ulp(sigma); v = v0 + r with v0 a multiple of g and ulp(t1)/(2(m-1)) < r < ulp(t1)/2^Mx
    # (t1 = big + (m-1) v0, that pass's total), so the same-sign remainders sum past a midpoint of t1 while
    # beta/2 does not reach it. p cancelling pads [2^k, -2^k] (p = 0, 1, 2, 3, 7, 15) sit above big, 60 bits
    # apart, one per pass with total 0, so the deciding check is at count p + 1 (1, 2, 3, 4, 8, 16).
    def planted(n, npads):
        Mx = (n + 1).bit_length()
        assert n == 2 ** Mx - 2
        m = n - 2 * npads
        big = rand_mant(30) * p2(int(rng.integers(-20, 20)))
        sigma = p2(Mx + ceil_log2(big))
        g = math.ulp(sigma)
        assert Fraction(big) % Fraction(g) == 0
        v0 = int(rng.integers(1, 64)) * g
        t1 = big + (m - 1) * v0
        assert Fraction(t1) == Fraction(big) + (m - 1) * Fraction(v0)
        u1 = math.ulp(t1)
        lo_r, hi_r = u1 / (2 * (m - 1)), u1 / 2 ** Mx
        assert lo_r < hi_r
        while True:  # v = v0 +- r rounds; the remainder is r = |v - v0| (exact), checked to stay in range
            v = v0 + float(rng.choice([-1, 1])) * float(lo_r + (hi_r - lo_r) * rng.uniform(0.05, 0.95))
            r = abs(v - v0)
            assert Fraction(r) == abs(Fraction(v) - Fraction(v0))
            if lo_r < r < hi_r and r < g / 2:  # q(v) = v0: the remainders are all +r or all -r
                break
        top = ceil_log2(big) + 60 * npads
        pads = []
        for i in range(npads):
            pads += [p2(top - 60 * i), -p2(top - 60 * i)]
        return pads + [big] + [v] * (m - 1)

    beta_names = defaultdict(list)  # deciding count -> beta mutants that act there
    for lab, (mut, _k) in MT.items():
        if "beta_shift" in mut and isinstance(mut["beta_where"], int):
            beta_names[mut["beta_where"]].append(lab)
    sizes = (254, 254, 510, 254, 1022)
    for npads in (0, 1, 2, 3, 7, 15):
        cnt = npads + 1
        need = {lab: 0 for lab in beta_names[cnt]}
        made = 0
        while made < 6 or (need and min(need.values()) < 12):
            n = sizes[made % len(sizes)]
            x = planted(n, npads)
            for lab in need:
                need[lab] += with_mut(MT[lab][0], R.model_S, np.array(x)) != S(x)
            add_sum(f"cert_exit_same_sign_pads{npads}", x, reuse=False)
            made += 1
            if made > 80:
                break
        print(f"  same-sign pads={npads}: {made} records, per-count kills {need}", file=sys.stderr)

    # ------------------------------------------------ sum: decaying-weight products
    for _ in range(15):
        n = int(rng.integers(256, 2000))
        r = float(rng.choice([0.99, 0.95, 0.9, 0.999]))
        w = np.empty(n)
        w[-1] = 1.0
        for t in range(n - 1, 0, -1):
            w[t - 1] = w[t] * r
        add_sum("decaying_weight_products", w * (rng.normal(size=n) * rng.choice([1.0, 1e100, 1e-100])), reuse=False)
    wg = np.empty(2000)  # G5's decaying weights times the gate's m1 losses
    wg[-1] = 1.0
    for t in range(1999, 0, -1):
        wg[t - 1] = wg[t] * float.fromhex("0x1.fae147ae147aep-1")
    tt = np.arange(1, 2001)
    add_sum("decaying_weight_products", (1 + 1 / 100 + ((7919 * tt + 104729) % 1009) / 1009 - 0.5) * wg, reuse=False)

    # ------------------------------------------------ sum: same-sign near-max vectors (power of two and not)
    nss = 0
    kills = {"sigma_exponent_minus1": 0, "b_e_minus1_for_non_powers": 0}
    cells = [(k, nt, mt) for k in range(8, 13) for nt in (0, 1) for mt in (0, 1)]
    while nss < 30 or min(kills.values()) < 12:
        k, nt, mt = cells[nss % len(cells)]
        n = 2 ** k - 2 if nt == 0 else 3 * 2 ** (k - 2)
        if n > 1100:
            n = 2 ** 10 - 2
        m = p2(int(rng.integers(-200, 200)))
        if mt == 1:
            m = m * (2 - rng.random() * 0.25)
        x = -m * (1 - rng.random(n) * p2(-20))
        x[0] = -m
        for lab in kills:
            kills[lab] += with_mut(MT[lab][0], R.model_S, x) != S(x)
        add_sum("same_sign_near_max", x, reuse=False)
        nss += 1
        if nss > 200:
            break
    print(f"  same_sign_near_max: {nss} records {kills}", file=sys.stderr)

    # ------------------------------------------------ mean / var / median (finite, n >= 1; var n >= 2)
    for fam, x in pool:
        xs = [hx(v) for v in x]
        add("mean", fam, {"x": xs}, {"v": hx(mean(x))})
        if len(x) >= 2:
            add("var", fam, {"x": xs}, {"v": hx(var(x))})
        add("median", fam, {"x": xs}, {"v": hx(median(x))})
    for x in ([-0.0, 1.0, -0.0, -1.0, -0.0], [-0.0, -0.0, 3.0, -2.0], [-1.0, -0.0, 0.0, 2.0], [5.0, -0.0, -3.0],
              [-0.0], [-0.0, -0.0], [0.0, -0.0], [-0.0, 0.0, -0.0], [-2.0, -0.0, 2.0], [-0.0, 7.0, -7.0, -0.0],
              [3.0, -0.0, -0.0, 1.0, -4.0], [-0.0, -0.0, -0.0], [-5.0, -0.0, 0.0, 5.0, 9.0, -0.0, -1.0]):
        add("median", "signed_zero", {"x": [hx(v) for v in x]}, {"v": hx(median(x))})
    for _ in range(10):  # median: ties and overflow of (a + b) / 2
        n = int(rng.integers(1, 30))
        x = list(rng.integers(-3, 4, size=n).astype(float))
        add("median", "ties", {"x": [hx(v) for v in x]}, {"v": hx(median(x))})
    for x in ([DMAX, DMAX], [-DMAX, -DMAX, 0.0, 1.0], [p2(-1074), p2(-1074)], [p2(-1074), 0.0]):
        add("median", "exponent_range", {"x": [hx(v) for v in x]}, {"v": hx(median(x))})
    for x in ([1.0, 1.0], [5.0] * 7, [1e100, -1e100], [p2(-1074)] * 3, [1.5, 1.5 + math.ulp(1.5)]):  # var edge
        add("var", "constant_and_tiny", {"x": [hx(v) for v in x]}, {"v": hx(var(x))})
        add("mean", "constant_and_tiny", {"x": [hx(v) for v in x]}, {"v": hx(mean(x))})

    # ------------------------------------------------ wmean (weights non-negative, not all zero, <= 1e100)
    for i, (fam, x) in enumerate(pool[::2]):
        n = len(x)
        if max(abs(v) for v in x) > 1e100:
            continue
        kd = i % 5
        if kd == 0:
            w = rng.random(n)
            w[rng.random(n) < 0.3] = 0.0
        elif kd == 1:
            w = 0.99 ** np.arange(n)[::-1].astype(float)
        elif kd == 2:
            w = np.exp2(rng.integers(-600, 300, size=n).astype(float)) * rng.random(n)
        elif kd == 3:
            w = rng.random(n) * p2(-1060)
        else:  # H2 underflow: scaled weights fall below 2^-1022
            w = rng.random(n) * np.exp2(rng.choice([300.0, -790.0], size=n))
        if not np.max(w) > 0:
            w[0] = 1.0
        w = np.minimum(w, 1e100)
        add("wmean", fam, {"x": [hx(v) for v in x], "w": [hx(v) for v in w]}, {"v": hx(wmean(x, w))})

    # ------------------------------------------------ frexp_e and pow2
    fe = set()
    for k in range(-1074, 1024):
        v = p2(k)
        for _ in range(3):
            if v > 0:
                fe.add(v)
            v = math.nextafter(v, 0)
        v = p2(k)
        for _ in range(2):
            v = math.nextafter(v, math.inf)
            if math.isfinite(v):
                fe.add(v)
    for _ in range(300):
        fe.add(float(rng.integers(1, 2 ** 52)) * p2(-1074))
    fe.update([p2(1023) * (1 - p2(-53)), p2(1023), DMAX, 1e100, 1e-100, 1e-310, 0.1, 3.0])
    for v in sorted(fe):
        add("frexp_e", "exponent", {"m": hx(v)}, {"e": frexp_e(v)})
    for k in range(-1074, 1024):
        add("pow2", "pow2", {"k": k}, {"p": hx(p2(k))})

    # ------------------------------------------------ scale_weights
    swl = []
    for k in (-1074, -1073, -1060, -1030, -1024, -1023, -1022, -1021, -500, -1, 0, 1, 300, 332):
        swl.append([p2(k), p2(k) * 0.5, 0.0, p2(k) * 0.75])
        swl.append([p2(k) * 1.5, p2(k), 0.0])
    for _ in range(10):  # two-multiply case (1 - e > 1023)
        swl.append(list(rng.random(8) * p2(-1023)))
    for _ in range(10):  # subnormal max
        swl.append(list(rng.random(6) * p2(-1040)))
    for _ in range(15):  # mixed magnitudes and zeros; scaling down into subnormals
        w = np.exp2(rng.integers(-1074, 330, size=12).astype(float)) * rng.random(12)
        w[rng.random(12) < 0.3] = 0.0
        if not np.max(w) > 0:
            w[0] = 1.0
        swl.append(list(np.minimum(w, 1e100)))
    swl += [[1.0] * 5, [1.0, 1.25, 1.5, 1.75], [1e100, 1e-200, 3.0], [DMAX * 0.9, 1.0]]
    for w in swl:
        add("scale_weights", "scale_weights", {"w": [hx(v) for v in w]}, {"u": [hx(v) for v in scale_weights(w)]})

    # ================================================ k* records
    def add_k(family, la, lb, w):
        la, lb, w = [float(v) for v in la], [float(v) for v in lb], [float(v) for v in w]
        k, rem = kstar(la, lb, w)
        add("kstar", family, {"la": [hx(v) for v in la], "lb": [hx(v) for v in lb], "w": [hx(v) for v in w]},
            {"k": int(k), "removed": [int(i) for i in rem]})
        return k

    def kfail(la, lb, w, lab):
        return with_mut(MT[lab][0], R.model_kstar, la, lb, w) != kstar(la, lb, w)

    def fit_adj(la, lb, w, adj, target_fn, exact=True):
        """Set lb[adj] (with la[adj] = 0, u[adj] = 1) so that the sum meets a target (exactly, or to the
        nearest double when exact=False); iterate, since the target depends on scale."""
        for _ in range(8):
            d = kstar_parts(la, lb, w)
            target, others_idx = target_fn(d)
            te = target - sum((Fraction(float(d["c"][t])) for t in others_idx), Fraction(0))
            tf = float(te)
            if exact and Fraction(tf) != te:
                return False
            if lb[adj] == tf:
                return True
            lb[adj] = tf
        return False

    # (a) R_j == tau exactly; groupings; rounded subtraction; lt
    need = {lab: 0 for lab in ("tau_(F*s)*(T*w)", "tau_(F*(s*T))*w", "tau_F*((s*T)*w)", "tau_F*(s*(T*w))",
                               "kstar_rounded_subtraction", "kstar_R_lt_tau")}
    n_a = tries = 0
    while (n_a < 20 or min(need.values()) < 12) and tries < 4000:
        tries += 1
        T = int(rng.integers(6, 30))
        j = int(rng.integers(1, min(5, T - 4) + 1))
        if rng.random() < 0.7:
            w = rng.choice([1.0, 1.25, 1.5, 1.75], size=T) if rng.random() < 0.5 else 1 + rng.random(T)
        else:
            w = np.ones(T)
        idx = rng.permutation(T)
        bigs, tail = idx[:j], idx[j:]
        adj = int(tail[0])
        w[adj] = 1.0
        la, lb = np.zeros(T), np.zeros(T)
        la[bigs] = np.round(rng.uniform(1, 10, size=j), 1)
        lb[bigs] = la[bigs] + np.round(rng.uniform(0.5, 3, size=j), 1)
        for t in tail[1:]:
            if rng.random() < 0.3:
                la[t] = lb[t] = np.round(rng.uniform(1, 10), 1)
        tau0 = FLOOR * (np.mean(np.abs(la)) + np.mean(np.abs(lb))) / 2 * T * np.mean(w)
        for t in tail[1:]:
            if la[t] == 0:
                f, e = math.frexp(tau0 * float(rng.uniform(-0.8, 0.8)))
                lb[t] = math.ldexp(round(f * 2 ** 44) / 2 ** 44, e)
        la, lb, w = list(la), list(lb), list(w)
        ok = fit_adj(la, lb, w, adj, lambda d: (Fraction(d["tau"]), [t for t in tail if t != adj]))
        if not ok:
            continue
        d = kstar_parts(la, lb, w)
        if kstar(la, lb, w)[0] != j or S(d["cs"][j:]) != d["tau"]:
            continue
        fails = {lab: kfail(la, lb, w, lab) for lab in need}
        if not (n_a < 20 or any(fails[lab] and need[lab] < 12 for lab in need)):
            continue
        add_k("kstar_R_equals_tau", la, lb, w)
        n_a += 1
        for lab in need:
            need[lab] += fails[lab]
    print(f"  kstar_R_equals_tau: {n_a} records, tries {tries}, {need}", file=sys.stderr)

    # (b) est-versus-exact straddles: some j in 1..P with (est_j <= tau) != (R_j <= tau)
    def est_vec(cs):
        return np.append(np.cumsum(np.asarray(cs)[::-1])[::-1], 0.0)

    got = {"down": 0, "up": 0}  # down: R_j <= tau < est_j; up: est_j <= tau < R_j
    need_b = {"kstar_est_unverified": 0, "kstar_accept_j0_unchecked": 0}
    tries = 0
    while (min(got.values()) < 15 or min(need_b.values()) < 12) and tries < 20000:
        tries += 1
        T = int(rng.integers(8, 40))
        j = int(rng.integers(1, 5))
        w = rng.choice([1.0, 1.25, 1.5, 1.75], size=T) if rng.random() < 0.5 else 1 + rng.random(T)
        idx = rng.permutation(T)
        bigs, tail = idx[:j], idx[j:]
        adj = int(tail[0])
        w[adj] = 1.0
        la, lb = np.zeros(T), np.zeros(T)
        la[bigs] = np.round(rng.uniform(1, 10, size=j), 1)
        lb[bigs] = la[bigs] + np.round(rng.uniform(8, 10, size=j), 1)
        run = 0.0
        for t in tail[1:]:
            a_ = round(float(rng.uniform(0, 10)), 1)
            dlt = round(float(rng.uniform(0.1, 4)), 1)
            sgn = -1.0 if run > 0 else 1.0
            la[t], lb[t] = a_, a_ + sgn * dlt
            run += sgn * dlt * w[t]
        la, lb, w = list(la), list(lb), list(w)
        delta_units = float(rng.uniform(-3, 3)) * T

        def tgt(d):
            return Fraction(d["tau"]) + Fraction(delta_units * 2.0 ** -52), [t for t in tail if t != adj]
        if not fit_adj(la, lb, w, adj, tgt, exact=False):
            continue
        d = kstar_parts(la, lb, w)
        if d["M"] <= 0 or d["M"] / T <= (FLOOR * d["scale"]) * d["wscale"]:
            continue
        cs, P, tau = d["cs"], d["P"], d["tau"]
        est = est_vec(cs)
        kinds = set()
        for jj in range(1, P + 1):
            re, ee = S(cs[jj:]) <= tau, est[jj] <= tau
            if re and not ee:
                kinds.add("down")
            if ee and not re:
                kinds.add("up")
        if not kinds:
            continue
        fails = {lab: kfail(la, lb, w, lab) for lab in need_b}
        useful = any(got[kd] < 15 for kd in kinds) or any(fails[lab] and need_b[lab] < 12 for lab in need_b)
        if not useful:
            continue
        add_k("kstar_est_straddle_" + "_".join(sorted(kinds)), la, lb, w)
        for kd in kinds:
            got[kd] += 1
        for lab in need_b:
            need_b[lab] += fails[lab]
    print(f"  kstar_est_straddle: {got}, tries {tries}, {need_b}", file=sys.stderr)

    # (c) ties decide removed (incl. T >= 17)
    nt = n17 = 0
    while nt < 25 or n17 < 10:
        T = int(rng.integers(5, 40))
        la = list(rng.integers(0, 5, size=T).astype(float))
        lb = list(rng.integers(0, 5, size=T).astype(float))
        w = list(np.ones(T) if rng.random() < 0.6 else rng.choice([1.0, 0.5], size=T))
        k, _ = kstar(la, lb, w)
        if k == 0:
            continue
        cs = kstar_parts(la, lb, w)["cs"]
        if k < T and cs[k - 1] == cs[k] and cs[k] > 0:
            add_k("kstar_ties", la, lb, w)
            nt += 1
            n17 += T >= 17

    # (d) the k* early exit at exact equality M/T == (FLOOR * scale) * wscale, and one ulp above
    need_d = {"kstar_no_early_exit": 0, "exit_F*(s*w)": 0}
    for side in (0, 1):
        made = tries = 0
        while (made < 22 or (side == 0 and min(need_d.values()) < 12)) and tries < 3000:
            tries += 1
            T = int(rng.choice([8, 16, 32]))
            w = np.ones(T) if rng.random() < 0.4 else rng.choice([1.0, 1.25, 1.5], size=T)
            la, lb = np.zeros(T), np.zeros(T)
            perm = rng.permutation(T)
            adj = int(perm[0])
            w[adj] = 1.0
            for pi in range((T - 1) // 2):
                a_, b_ = perm[1 + 2 * pi], perm[2 + 2 * pi]
                x_, y_ = np.round(rng.uniform(1, 10, size=2), 1)
                w[b_] = w[a_]
                la[a_], lb[a_], la[b_], lb[b_] = x_, y_, y_, x_
            la, lb, w = list(la), list(lb), list(w)

            def tgt(d):
                thr = (FLOOR * d["scale"]) * d["wscale"]
                target = thr * T if side == 0 else math.nextafter(thr * T, math.inf)
                return Fraction(target), [t for t in range(T) if t != adj]
            if not fit_adj(la, lb, w, adj, tgt):
                continue
            d = kstar_parts(la, lb, w)
            thr = (FLOOR * d["scale"]) * d["wscale"]
            if not ((side == 0 and d["M"] / T == thr) or (side == 1 and d["M"] / T > thr)):
                continue
            fails = {lab: kfail(la, lb, w, lab) for lab in need_d}
            if made >= 22 and not any(fails[lab] and need_d[lab] < 12 for lab in need_d):
                continue
            add_k("kstar_early_exit_equal" if side == 0 else "kstar_early_exit_above", la, lb, w)
            made += 1
            for lab in need_d:
                need_d[lab] += fails[lab]
    print(f"  kstar_early_exit: {need_d}", file=sys.stderr)

    # (e) H2: weights at 2^+-300 scales; drawn until no-H2 and raw-wscale mutants each fail >= 12
    # ([0.5, 1) scaling is not chased here: k* is invariant to an exact power-of-two rescale, so that mutant
    # is caught by the scale_weights records instead.)
    need_e = {"no_h2_scaling": 0, "wscale_raw_w": 0}
    i = 0
    while min(need_e.values()) < 12 or i < 28:
        scl = 300 if i % 2 == 0 else -300
        T = int(rng.integers(6, 20))
        w = list(rng.choice([1.0, 1.25, 1.5, 1.75], size=T) * p2(scl))
        lev = (1e-236 if i % 8 == 1 else 1e-222) if (scl < 0 and i % 4 == 1) else 1.0
        la = list(np.round(rng.uniform(0, 4, size=T), 1) * lev)
        lb = list(np.round(rng.uniform(0, 4, size=T), 1) * lev)
        if S([u_ * (b_ - a_) for u_, a_, b_ in zip(scale_weights(w), la, lb)]) < 0:
            la, lb = lb, la
        for lab in need_e:
            need_e[lab] += kfail(la, lb, w, lab)
        add_k("kstar_h2_scale", la, lb, w)
        i += 1
        if i > 300:
            break
    print(f"  kstar_h2_scale: {i} records {need_e}", file=sys.stderr)
    add_k("kstar_h2_1e-310", [1e-20] * 10, [3e-20] * 10, [1e-310] * 10)
    la8 = [1e-20] * 8
    add_k("kstar_h2_1e-310", la8, [a + m * 1e-21 for a, m in zip(la8, (1, 2, 1, 1, 9, 1, 1, 1))], [1e-310] * 8)
    for _ in range(10):
        T = int(rng.integers(6, 15))
        add_k("kstar_h2_1e-310", list(np.round(rng.uniform(0, 4, size=T), 1) * 1e-20),
              list(np.round(rng.uniform(0, 4, size=T), 1) * 1e-20), list(rng.uniform(1, 2, size=T) * 1e-310))
    for _ in range(12):  # H2 underflow: some scaled weights fall into the subnormal range and lose bits
        T = int(rng.integers(6, 20))
        w = rng.uniform(1, 2, size=T) * np.exp2(rng.choice([300.0, -760.0, -770.0], size=T))
        w[0] = 1.5 * p2(300)
        la = np.round(rng.uniform(0, 4, size=T), 1)
        lb = np.round(rng.uniform(0, 4, size=T), 1)
        tiny = w < p2(0)
        lb[tiny] = la[tiny] + np.round(rng.uniform(0.1, 3, size=int(tiny.sum())), 1) * 1e90
        if S([u_ * (b_ - a_) for u_, a_, b_ in zip(scale_weights(w), la, lb)]) < 0:
            la, lb = lb, la
        add_k("kstar_h2_underflow", list(la), list(lb), list(w))

    # (f) realistic records incl. decaying weights
    for i in range(60):
        T = int(rng.integers(5, 150))
        la = np.round(rng.gamma(2, 1, size=T), 1)
        lb = np.round(la + rng.normal(0.2, 1, size=T), 1)
        w = 0.99 ** np.arange(T)[::-1].astype(float) if i % 3 == 0 else (np.ones(T) if i % 3 == 1 else rng.random(T) + 0.1)
        if S(list(np.asarray(w) * (lb - la))) < 0:
            la, lb = lb, la
        add_k("kstar_realistic", list(la), list(lb), list(w))

    # ------------------------------------------------ sum: the rescale trigger's exact boundary (appended last
    # so earlier record indices stay stable). [2^b, -2^b, 2^-1074] padded with zeros to n: a + ceil_log2(m) is
    # 1022 (plain path keeps the 2^-1074 bit) or 1023 (rescaled path loses it). n = 6 has n + 2 a power of two.
    for n in (3, 6, 14):
        for target in (1022, 1023):
            b = target - (n + 1).bit_length()
            add_sum("rescale_trigger_boundary", [p2(b), -p2(b), p2(-1074)] + [0.0] * (n - 3), reuse=False)
    return records


# ==================================================================== checks
def _parse(rec):
    i = rec["inputs"]
    arr = lambda key: np.array([float.fromhex(s) for s in i[key]])
    return {key: (arr(key) if isinstance(val, list) else val) for key, val in i.items()}


def model_eval(rec, parsed):
    k = rec["kind"]
    i = parsed
    if k == "sum":
        return {"s": H(R.model_S(i["x"]))}
    if k == "frexp_e":
        return {"e": math.frexp(float.fromhex(i["m"]))[1]}
    if k == "pow2":
        return {"p": H(float.fromhex(f"0x1p{i['k']}"))}
    if k == "scale_weights":
        return {"u": [H(float(v)) for v in R.model_scale_weights(i["w"])]}
    if k == "mean":
        return {"v": H(R.model_mean(i["x"]))}
    if k == "var":
        return {"v": H(R.model_var(i["x"]))}
    if k == "median":
        return {"v": H(R.model_median(i["x"]))}
    if k == "wmean":
        return {"v": H(R.model_wmean(i["x"], i["w"]))}
    if k == "kstar":
        kk, rem = R.model_kstar(i["la"], i["lb"], i["w"])
        return {"k": int(kk), "removed": rem}
    raise ValueError(k)


def _fails(rec, parsed):
    try:
        return model_eval(rec, parsed) != rec["expected"]
    except Exception:
        return True


def mutant_check(records):
    with np.errstate(over="ignore", invalid="ignore"):  # var on +-DMAX data overflows by design (8.1 +Inf rule)
        return _mutant_check(records)


def _mutant_check(records):
    parsed = [_parse(r) for r in records]
    R.MUT.clear()
    R.CHECK_FSUM[0] = True
    bad = [r for r, p in zip(records, parsed) if _fails(r, p)]
    R.CHECK_FSUM[0] = False
    if bad:
        raise SystemExit(f"REFUSING: unmutated model disagrees with the reference on {len(bad)} records; "
                         f"first {bad[0]['kind']}/{bad[0]['family']}")
    table = {}
    for lab, (mut, kinds) in R.mutant_table().items():
        R.MUT.clear()
        R.MUT.update(mut)
        fam = Counter()
        try:
            for r, p in zip(records, parsed):
                if r["kind"] in kinds and _fails(r, p):  # other kinds never reach the mutated code
                    fam[r["kind"] + "/" + r["family"]] += 1
        finally:
            R.MUT.clear()
        table[lab] = fam
    return table


def serialize(records, seed=SEED):
    lines = [json.dumps(r, separators=(",", ":")) for r in records]
    return '{"format": 1, "seed": %d, "records": [\n' % seed + ",\n".join(lines) + "\n]}\n"


def pinned_numpy():
    with open(os.path.join(os.path.dirname(os.path.abspath(__file__)), "requirements-parity.txt")) as fh:
        for line in fh:
            if line.startswith("numpy=="):
                return line.strip().split("==", 1)[1]
    raise SystemExit("REFUSING: no numpy pin in requirements-parity.txt")


def main(argv):
    out = argv[1] if len(argv) > 1 else "primitives.json"
    if np.__version__ != pinned_numpy():
        raise SystemExit(f"REFUSING: numpy {np.__version__}, but the fixture is built with numpy {pinned_numpy()} "
                         "(requirements-parity.txt); other versions draw different inputs")
    records = build(SEED)
    table = mutant_check(records)
    print("mutant failures (records):", file=sys.stderr)
    for lab, fam in table.items():
        top = ", ".join(f"{k}:{v}" for k, v in fam.most_common(3))
        print(f"  {lab:32s} {sum(fam.values()):6d}   {top}", file=sys.stderr)
    weak = [lab for lab, fam in table.items() if sum(fam.values()) < MIN_KILLS]
    if weak:
        raise SystemExit(f"REFUSING: mutants failing on fewer than {MIN_KILLS} records: {weak}")
    body = serialize(records).encode()
    if len(body) >= MAX_BYTES:
        raise SystemExit(f"REFUSING: file would be {len(body)} bytes (limit {MAX_BYTES})")
    with open(out, "wb") as fh:
        fh.write(body)
    c = Counter((r["kind"], r["family"]) for r in records)
    print(f"wrote {out}: {len(body)} bytes, {len(records)} records", file=sys.stderr)
    for kind in ("sum", "frexp_e", "pow2", "scale_weights", "mean", "var", "median", "wmean", "kstar"):
        fams = {f: n for (k, f), n in sorted(c.items()) if k == kind}
        print(f"  {kind:14s} {sum(fams.values()):6d}  {fams}", file=sys.stderr)


if __name__ == "__main__":
    main(sys.argv)
