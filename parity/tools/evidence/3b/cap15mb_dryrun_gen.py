"""make_primitive_cases.py dry run: builds primitives.json per 8.7.5, with exact expected values and mutant check."""
import json, math, random, sys, os
from fractions import Fraction
import numpy as np
import cap15mb_dryrun_prim as prim  # the dry run's prototype primitives (same folder)

SEED = 20261121
rng = random.Random(SEED)
nrng = np.random.default_rng(SEED)
OUT = sys.argv[1] if len(sys.argv) > 1 else "primitives.json"
D = 2 ** 1074
F = 1e-12
INF, NAN = math.inf, math.nan
p2 = lambda k: float.fromhex(f"0x1p{k}")


# ---------------- reference (independent of prim) ----------------
def toint(x):
    n, d = x.as_integer_ratio()
    return n * (D // d)


def ceil_log2(m):
    f, e = math.frexp(m)
    return e - 1 if f == 0.5 else e


def ref_S(xs):
    xs = [float(v) for v in xs]
    if not xs:
        return 0.0
    if any(math.isnan(v) for v in xs):
        return NAN
    hp, hn = INF in xs, -INF in xs
    if hp and hn:
        return NAN
    if hp:
        return INF
    if hn:
        return -INF
    m = max(abs(v) for v in xs)
    if m == 0:
        return 0.0
    n = len(xs)
    if (n + 1).bit_length() + ceil_log2(m) > 1022:
        ys = [v * p2(-64) for v in xs]
        return float(Fraction(sum(toint(v) for v in ys), D)) * p2(64)
    return float(Fraction(sum(toint(v) for v in xs), D))


def ref_mean(x):
    return ref_S(x) / len(x)


def ref_var(x):
    n = len(x)
    m = ref_mean(x)
    d = [v - m for v in x]
    sdd = ref_S([v * v for v in d])
    if sdd == INF:
        return INF
    sd = ref_S(d)
    return max(0.0, sdd - (sd * sd) / n) / (n - 1)


def ref_median(x):
    s = sorted(x)  # Python sort is stable
    n = len(s)
    h = n // 2
    r = s[h] if n % 2 else (s[h - 1] + s[h]) / 2.0
    return 0.0 if r == 0 else r


def ref_scale(w):
    m = max(abs(v) for v in w)
    assert m > 0
    e = math.frexp(m)[1]
    k = 1 - e
    if k <= 1023:
        return [v * p2(k) for v in w]
    return [(v * p2(1023)) * p2(k - 1023) for v in w]


def ref_wmean(x, w):
    u = ref_scale(w)
    return ref_S([a * b for a, b in zip(x, u)]) / ref_S(u)


def ref_kstar_full(la, lb, w):
    """returns (k, removed, info) with info for family predicates"""
    T = len(la)
    u = ref_scale(w)
    c = [ui * (b - a) for ui, a, b in zip(u, la, lb)]
    M = ref_S(c)
    scale = (ref_mean([abs(v) for v in la]) + ref_mean([abs(v) for v in lb])) / 2.0
    wscale = ref_mean(u)
    th = (F * scale) * wscale
    info = dict(M=M, T=T, th=th, scale=scale, wscale=wscale, c=c)
    if M <= 0 or M / T <= th:
        info["exit"] = True
        return 0, [], info
    info["exit"] = False
    order = sorted(range(T), key=lambda i: (-c[i], i))
    cs = [c[i] for i in order]
    P = sum(1 for v in cs if v > 0)
    tau = ((F * scale) * T) * wscale
    ints = [toint(v) for v in cs]
    m = max(abs(v) for v in cs)
    assert (T + 1).bit_length() + ceil_log2(m) <= 1022
    suf = [0] * (T + 1)
    for i in range(T - 1, -1, -1):
        suf[i] = suf[i + 1] + ints[i]
    Rj = [float(Fraction(suf[j], D)) for j in range(T + 1)]
    k = next(j for j in range(1, P + 1) if Rj[j] <= tau)
    info.update(tau=tau, Rj=Rj, P=P, cs=cs, order=order)
    return k, order[:k], info


# ---------------- records ----------------
recs = []
fam_of = []


def hx(v):
    return float(v).hex()


def add(kind, fam, inputs, expected):
    recs.append({"kind": kind, "inputs": inputs, "expected": expected})
    fam_of.append(fam)


def add_sum(x, fam, also=True):
    x = [float(v) for v in x]
    add("sum", fam, {"x": [hx(v) for v in x]}, {"s": hx(ref_S(x))})
    if also and len(x) <= 600:
        fin = all(math.isfinite(v) for v in x)
        if x:
            add("mean", fam, {"x": [hx(v) for v in x]}, {"v": hx(ref_mean(x))})
        if fin and x:
            add("median", fam, {"x": [hx(v) for v in x]}, {"v": hx(ref_median(x))})
        if fin and len(x) >= 2:
            add("var", fam, {"x": [hx(v) for v in x]}, {"v": hx(ref_var(x))})


def rnd_float(emin, emax):
    return math.ldexp(rng.random() + 0.5, rng.randint(emin, emax)) * rng.choice((1, -1))


# cancellation
for _ in range(70):
    n = rng.choice([3, 5, 10, 50, 200, 255, 256, 300, 1000])
    base = [rnd_float(-30, 60) for _ in range(n // 2)]
    x = base + [-v * (1 + rng.choice([0, 2 ** -52, -2 ** -53, 2 ** -40])) for v in base] + [rnd_float(-80, -20) for _ in range(n - 2 * (n // 2))]
    rng.shuffle(x)
    add_sum(x, "cancel")
# full exponent range
for _ in range(70):
    n = rng.choice([2, 7, 31, 100, 257, 600, 1000])
    x = [math.ldexp(rng.random(), rng.randint(-1074, 1000)) * rng.choice((1, -1)) for _ in range(n)]
    add_sum(x, "fullrange")
# half-ulp ties
for _ in range(60):
    a = rnd_float(-100, 100)
    h = math.ulp(a) / 2
    for s in (1, -1):
        add_sum([a, s * h], "tie2")
for s in (1, -1):
    for _ in range(25):
        a = abs(rnd_float(-100, 100)) * rng.choice((1, -1))
        h = math.ulp(a) / 2
        add_sum([a, h, s * h * p2(-70)], "tie3")
        add_sum([a, -h, s * h * p2(-70)], "tie3")
# padded ties at n >= 256 (extraction branch in Python)
for _ in range(25):
    a = rnd_float(-10, 10)
    h = math.ulp(a) / 2
    s = rng.choice((1, -1))
    pad = [rnd_float(-200, -150) for _ in range(150)]
    x = [a, h, s * h * p2(-70)] + pad + [-v for v in pad]
    rng.shuffle(x)
    add_sum(x, "tie3pad")
# same-sign negative family (sigma / b mutant catcher)
cells = []
for k in range(8, 13):
    for n in (2 ** k - 2, 3 * 2 ** (k - 2)):
        for pw in (True, False):
            cells.append((n, pw))


def negvec(n, pw):
    m = p2(rng.randint(-20, 20)) if pw else math.ldexp(1 + rng.random() * 0.999, rng.randint(-20, 20))
    return [-m * (1 - rng.random() * 2 ** -20) for _ in range(n)]


neg_recs = []
for cell in cells:
    for _ in range(2):
        neg_recs.append(negvec(*cell))


def mut_fail_sum(x, mut):
    prim.MUT = {mut}
    try:
        r = prim._xsum(np.array(x), _branch="extract")
    finally:
        prim.MUT = set()
    return r.hex() != ref_S(x).hex()


ci = 0
while True:
    fs = sum(mut_fail_sum(x, "sigma_mut") for x in neg_recs)
    fb = sum(mut_fail_sum(x, "b_mut") for x in neg_recs)
    if (fs >= 10 and fb >= 10) or len(neg_recs) > 400:
        break
    neg_recs.append(negvec(*cells[ci % len(cells)]))
    ci += 1
for x in neg_recs:
    add_sum(x, "negsame", also=False)
# subnormals
for _ in range(80):
    n = rng.choice([1, 2, 5, 40, 300])
    x = [math.ldexp(rng.random(), -1022) * rng.choice((1, -1)) for _ in range(n)]
    if rng.random() < 0.5:
        x += [rnd_float(-1022, -900) for _ in range(3)]
    add_sum(x, "subnormal")
# signed zeros
add_sum([-0.0], "zeros")
for n in (2, 3, 4, 5, 6, 7, 10, 255, 256, 300, 1001):
    add_sum([-0.0] * n, "zeros")
for n in (3, 4, 5, 6):
    x = [-0.0] * n
    x[0] = 0.0
    add_sum(x, "zeros")
# exact zero results
for _ in range(40):
    n = rng.choice([2, 10, 128, 300, 600])
    base = [rnd_float(-500, 500) for _ in range(n)]
    x = base + [-v for v in base]
    rng.shuffle(x)
    add_sum(x, "exactzero")
# lengths around 256 and powers of two
for n in (254, 255, 256, 257, 258, 510, 511, 512, 513, 1023, 1024, 1025, 2047, 2048):
    for _ in range(2):
        add_sum([rnd_float(-60, 60) for _ in range(n)], "lengths")
# rescale trigger: a + b in {1021..1024}
for target in (1021, 1022, 1023, 1024):
    for n in (3, 10, 100, 300, 1000):
        for _ in range(4):
            a = (n + 1).bit_length()
            b = target - a
            m = math.ldexp(0.5 + rng.random() * 0.5, b)
            if rng.random() < 0.3:
                m = p2(b)
            small = [math.ldexp(rng.random() + 0.5, rng.randint(-1060, -959)) * rng.choice((1, -1)) for _ in range(n - 2)]
            x = [m, -m] + small
            rng.shuffle(x)
            add_sum(x, f"trigger{target}")
# n * max overflowing
for n in (2, 3, 5, 300):
    for _ in range(4):
        x = [math.ldexp(0.5 + rng.random() / 2, 1024) * 0.999 for _ in range(n)]
        if rng.random() < 0.5:
            x[0] = -x[0]
        add_sum(x, "overflow")
add_sum([1.7976931348623157e308, -1.7976931348623157e308, 1e308], "overflow")
# non-finite
for x in ([NAN], [INF], [-INF], [INF, -INF], [1.0, NAN, INF], [INF, -INF, NAN], [NAN, -INF], [2.0, INF, 3.0],
          [-1.0, -INF], [INF] * 300, [INF, -INF] + [1.0] * 300, [1.0] * 299 + [NAN]):
    add_sum(x, "nonfinite")
# early-exit families
for n in (300, 5000):
    for eps in (p2(-1000), -p2(-1000), 0.0):
        for _ in range(12 if n == 300 else 5):
            A = rnd_float(-5, 40)
            h = math.ulp(A) / 2 * rng.choice((1, -1))
            npair = (n - 3) // 2
            x = [A, h, eps]
            e0 = math.frexp(A)[1] - 60
            for i in range(npair):
                d = math.ldexp(rng.random() + 0.5, int(e0 - i * (940 + e0) / npair))
                x += [d, -d]
            x = x[:n] + [0.0] * (n - len(x))
            rng.shuffle(x)
            add_sum(x, "planted", also=False)
for n in (300, 1500):
    for r in (0.99, 0.95, 0.9, 0.8):
        for _ in range(6 if n == 300 else 3):
            w = [1.0] * n
            for t in range(n - 1, 0, -1):
                w[t - 1] = w[t] * r
            L = [1 + rng.random() for _ in range(n)]
            if rng.random() < 0.5:
                L = [rng.gauss(0, 1) for _ in range(n)]
            if rng.random() < 0.3:
                L = [v * 1e100 for v in L]
            add_sum([a * b for a, b in zip(L, w)], "decayprod", also=False)
# mean/var/median extras on plain data
for _ in range(80):
    n = rng.choice([2, 3, 4, 5, 8, 9, 100, 301])
    x = [round(rng.gauss(0, 3), 1) for _ in range(n)]
    add_sum(x, "decimal")

# frexp_e / pow2
fx = set()
for k in range(-1074, 1023):
    p = p2(k)
    v = p
    for _ in range(3):
        fx.add(v)
        v = math.nextafter(v, INF)
    v = p
    for _ in range(3):
        v = math.nextafter(v, 0)
        if v > 0:
            fx.add(v)
fx.add(math.nextafter(p2(1023), 0))
for _ in range(1000):
    fx.add(math.ldexp(rng.random(), -1022) or p2(-1074))
for _ in range(1000):
    fx.add(math.ldexp(0.5 + rng.random() / 2, rng.randint(-1021, 1022)))
for m in sorted(fx):
    if 0 < m < p2(1023):
        add("frexp_e", "frexp", {"m": hx(m)}, {"e": math.frexp(m)[1]})
for k in range(-1074, 1024):
    add("pow2", "pow2", {"k": k}, {"p": hx(p2(k))})

# scale_weights
SW = []
for k in (-1074, -1060, -1023, -1022, -300, -1, 0, 1, 300, 332):
    SW.append([p2(k)] * 3)
    SW.append([p2(k), p2(k - 5) if k - 5 >= -1074 else 0.0, 0.0])
for _ in range(20):
    SW.append([math.ldexp(rng.random(), -1030) for _ in range(5)])  # subnormal m (two multiplies)
for _ in range(20):
    SW.append([math.ldexp(rng.random() + 0.1, rng.randint(-1070, 330)) if rng.random() > 0.2 else 0.0 for _ in range(8)] + [1e-300])
for _ in range(20):
    SW.append([rng.random() * 10 ** rng.randint(-5, 99) for _ in range(6)] + [0.0])
SW.append([1.0, 1.0, 1.0])
SW.append([1e100, 1e-300, 0.0])
SW.append([1e-310] * 4)
for w in SW:
    add("scale_weights", "sw", {"w": [hx(v) for v in w]}, {"u": [hx(v) for v in ref_scale(w)]})

# wmean
for _ in range(150):
    n = rng.choice([2, 5, 12, 100, 300])
    x = [round(rng.gauss(0, 3), 1) * rng.choice([1, 1e-20, 1e50]) for _ in range(n)]
    sc = rng.choice([1.0, p2(300), p2(-300), 1e-310, 1e100, 1e-200])
    w = [rng.random() * sc if rng.random() > 0.1 else 0.0 for _ in range(n)]
    if max(w) == 0:
        w[0] = sc
    add("wmean", "wmean", {"x": [hx(v) for v in x], "w": [hx(v) for v in w]}, {"v": hx(ref_wmean(x, w))})

# ---------------- kstar ----------------
kfam = {}


def add_k(la, lb, w, fam):
    k, rem, info = ref_kstar_full(la, lb, w)
    add("kstar", fam, {"la": [hx(v) for v in la], "lb": [hx(v) for v in lb], "w": [hx(v) for v in w]},
        {"k": k, "removed": rem})
    return k, info


def tau_of(la, lb, w, grouping="ref"):
    _, _, info = ref_kstar_full(la, lb, w)
    s, ws, T = info["scale"], info["wscale"], len(la)
    if grouping == "A":
        return (F * s) * (T * ws)
    if grouping == "B":
        return F * ((s * T) * ws)
    return ((F * s) * T) * ws


def eq_panel(T, nbig, wkind, target="ref"):
    """remainder after removing nbig big contributions equals tau (grouping `target`) exactly."""
    la = [rng.uniform(1, 5) for _ in range(T)]
    w = [1.0] * T if wkind == "unit" else [rng.choice([1.0, 1.25, 1.5, 1.75, 1.1, 1.3]) for _ in range(T)]
    if wkind == "scaled":
        w = [v * p2(300) for v in w]
    lb = la[:]
    for i in range(nbig):
        lb[i] = la[i] + rng.uniform(1, 3)
    j = nbig  # the period carrying the remainder: la = 0 so c = u * lb exactly when u * lb exact
    la[j] = 0.0
    for _ in range(6):
        t = tau_of(la, lb, w, target)
        u = ref_scale(w)
        lb[j] = t / u[j]
        if u[j] * lb[j] != t:
            return None
    if tau_of(la, lb, w, target) != u[j] * lb[j]:
        return None
    return la, lb, w


cnt = {k: 0 for k in ("i", "ii", "iii", "iv", "v", "vi", "iiA", "iiB")}
tries = 0
while (cnt["i"] < 25 or cnt["iiA"] < 22 or cnt["iiB"] < 22) and tries < 20000:
    tries += 1
    T = rng.choice([5, 7, 12, 17, 40, 6, 11])
    tgt = rng.choice(["ref", "A", "B"])
    p = eq_panel(T, rng.randint(1, 3), rng.choice(["unit", "w", "scaled"]), tgt)
    if p is None:
        continue
    la, lb, w = p
    k, _r, info = ref_kstar_full(la, lb, w)
    if info["exit"]:
        continue
    ti = info["Rj"][k] == info["tau"]
    tA, tB = tau_of(la, lb, w, "A"), tau_of(la, lb, w, "B")
    sides = lambda tt: tt != info["tau"] and any((r <= tt) != (r <= info["tau"]) for r in info["Rj"][1:info["P"] + 1])
    if ti and cnt["i"] < 25 and tgt == "ref":
        add_k(la, lb, w, "k_i"); cnt["i"] += 1
    elif tgt == "A" and sides(tA) and cnt["iiA"] < 22:
        add_k(la, lb, w, "k_iiA"); cnt["iiA"] += 1
    elif tgt == "B" and sides(tB) and cnt["iiB"] < 22:
        add_k(la, lb, w, "k_iiB"); cnt["iiB"] += 1
# (iii) rounded subtraction differs; (iv) ties
tries = 0
while (cnt["iii"] < 25 or cnt["iv"] < 25) and tries < 20000:
    tries += 1
    T = rng.choice([4, 6, 10, 17, 20, 30])
    kind = rng.random()
    if kind < 0.5:
        la = [float(rng.randint(0, 4)) for _ in range(T)]
        lb = [float(rng.randint(0, 4)) for _ in range(T)]
        w = [1.0] * T if rng.random() < 0.6 else [rng.choice([1.0, 2.0, 0.5]) for _ in range(T)]
    else:
        la = [rng.uniform(1, 2) for _ in range(T)]
        lb = [v + rng.choice([1e6, 1.0, -1.0, 1e-9]) * rng.random() for v in la]
        w = [rng.uniform(0.5, 1.5) for _ in range(T)]
    k, _r, info = ref_kstar_full(la, lb, w)
    if k == 0:
        continue
    prim.MUT = {"rounded_sub"}
    km, _ = prim._breakdown_number_core(la, lb, w)
    prim.MUT = set()
    if km != k and cnt["iii"] < 25:
        add_k(la, lb, w, "k_iii"); cnt["iii"] += 1
        continue
    cs = info["cs"]
    tied = any(cs[i] == cs[i + 1] for i in range(min(k, T - 1)) if cs[i] > 0)
    if tied and cnt["iv"] < 25 and (cnt["iv"] < 15 or T >= 17):
        add_k(la, lb, w, "k_iv"); cnt["iv"] += 1
# targeted (iii): big c plus remainder near tau
tries = 0
while cnt["iii"] < 25 and tries < 5000:
    tries += 1
    p = eq_panel(rng.choice([6, 9, 13]), rng.randint(1, 3), "w")
    if p is None:
        continue
    la, lb, w = p
    for i in range(3):
        lb[i] = la[i] + rng.uniform(1e3, 1e6)
    k, _r, info = ref_kstar_full(la, lb, w)
    if k == 0:
        continue
    prim.MUT = {"rounded_sub"}
    km, _ = prim._breakdown_number_core(la, lb, w)
    prim.MUT = set()
    if km != k:
        add_k(la, lb, w, "k_iii"); cnt["iii"] += 1
# (v) early exit at equality and both sides
tries = 0
side_cnt = {"eq": 0, "below": 0, "above": 0}
while min(side_cnt.values()) < 22 and tries < 20000:
    tries += 1
    T = rng.choice([4, 8, 16, 5, 10, 7])
    la = [rng.uniform(1, 5) for _ in range(T)]
    lb = la[:]
    w = [1.0] * T if rng.random() < 0.5 else [rng.choice([1.0, 1.25, 1.5]) for _ in range(T)]
    j = rng.randrange(T)
    la[j] = 0.0
    u = ref_scale(w)
    ok = True
    for _ in range(6):
        _, _, info = ref_kstar_full(la, lb, w)
        th = info["th"]
        Mt = th * T
        lb[j] = Mt / u[j]
        if u[j] * lb[j] != Mt:
            ok = False
            break
    if not ok:
        continue
    _, _, info = ref_kstar_full(la, lb, w)
    if info["M"] / T != info["th"]:
        continue
    side = rng.choice(["eq", "below", "above"])
    if side != "eq":
        for _ in range(rng.randint(1, 3)):
            lb[j] = math.nextafter(lb[j], INF if side == "above" else 0)
        _, _, info = ref_kstar_full(la, lb, w)
        mt = info["M"] / T
        if (side == "above") != (mt > info["th"]):
            continue
    if side_cnt[side] < 22:
        add_k(la, lb, w, "k_v_" + side); side_cnt[side] += 1
# (vi) weights at 2^300 and 2^-300 scale, and 1e-310 panels
for sc, losssc in ((p2(300), 1.0), (p2(-300), 1.0), (p2(-300), 1e-15 * 1e-200), (1e-310, 1e-20)):
    for _ in range(12):
        T = rng.choice([6, 8, 10, 15])
        la = [rng.uniform(1, 2) * losssc for _ in range(T)]
        lb = [v + rng.choice([1, 2, 1, 9]) * 0.1 * losssc * rng.random() for v in la]
        w = [sc * rng.choice([1.0, 1.25, 1.5, 1.75]) for _ in range(T)]
        add_k(la, lb, w, "k_vi")
la = [1e-20] * 8
lb = [a + m * 1e-21 for a, m in zip(la, (1, 2, 1, 1, 9, 1, 1, 1))]
add_k(la, lb, [1e-310] * 8, "k_vi")
for lv in (1e-20, 3e-20):
    la = [lv * (1 + 0.01 * i) for i in range(10)]
    lb = [a * 1.1 for a in la]
    add_k(la, lb, [1e-310] * 10, "k_vi")
# realistic
for _ in range(70):
    T = rng.choice([12, 50, 200, 300, 400])
    la = [rng.gauss(1, 0.3) for _ in range(T)]
    lb = [v + rng.gauss(0.02, 0.3) for v in la]
    w = [1.0] * T
    if rng.random() < 0.5:
        w = [1.0] * T
        for t in range(T - 1, 0, -1):
            w[t - 1] = w[t] * 0.99
    add_k(la, lb, w, "k_real")

# ---------------- mutant check ----------------
def run_rec(r):
    """evaluate prim (current MUT) on a record; return True if it matches expected bit for bit"""
    k, I, E = r["kind"], r["inputs"], r["expected"]
    f = lambda s: float.fromhex(s)
    try:
        if k == "sum":
            x = np.array([f(s) for s in I["x"]])
            br = "extract" if MUTMODE[0] == "extract" else None
            return prim._xsum(x, _branch=br).hex() == E["s"]
        if k == "mean":
            return prim._xmean(np.array([f(s) for s in I["x"]])).hex() == E["v"]
        if k == "var":
            return float(prim._xvar(np.array([f(s) for s in I["x"]]))).hex() == E["v"]
        if k == "median":
            return prim._xmedian(np.array([f(s) for s in I["x"]])).hex() == E["v"]
        if k == "wmean":
            x = np.array([f(s) for s in I["x"]]); w = np.array([f(s) for s in I["w"]])
            u = prim._scale_weights(w)
            return prim._xwmean(x, u, prim._xsum(u)).hex() == E["v"]
        if k == "scale_weights":
            u = prim._scale_weights(np.array([f(s) for s in I["w"]]))
            return [v.hex() for v in u.tolist()] == E["u"]
        if k == "frexp_e":
            return prim._frexp_e(f(I["m"])) == E["e"]
        if k == "pow2":
            return prim._p2(I["k"]).hex() == E["p"]
        if k == "kstar":
            kk, rem = prim._breakdown_number_core(*[np.array([f(s) for s in I[n]]) for n in ("la", "lb", "w")])
            return kk == E["k"] and rem == E["removed"]
    except Exception:
        return False


MUTMODE = ["default"]
base_fail = [i for i, r in enumerate(recs) if not run_rec(r)]
MUTMODE[0] = "extract"
base_fail_x = [i for i, r in enumerate(recs) if r["kind"] == "sum" and not run_rec(r)]
print("records", len(recs), "baseline failures default/extract:", len(base_fail), len(base_fail_x))
for i in base_fail[:5] + base_fail_x[:5]:
    print("  FAIL", fam_of[i], recs[i]["kind"])
# both forced branches
MUTMODE[0] = "fsum_forced"
nf = 0
for r in recs:
    if r["kind"] == "sum":
        x = np.array([float.fromhex(s) for s in r["inputs"]["x"]])
        x0 = x.copy()
        if prim._xsum(x, _branch="fsum").hex() != r["expected"]["s"]:
            nf += 1
        assert np.array_equal(x0.view(np.int64), x.view(np.int64))
print("fsum-branch failures:", nf)

MUTANTS = ["sigma_mut", "b_mut", "no_halfeven", "one_pass", "median_nozero", "lt", "tauA", "tauB", "rounded_sub",
           "no_kexit", "half_scale", "no_h2", "wscale_raw", "beta_mut"]
report = {}
ok_all = True
for mname in MUTANTS:
    prim.MUT = {mname}
    MUTMODE[0] = "extract"   # S mutants live in the extraction; evaluated on that branch
    fails = {}
    for i, r in enumerate(recs):
        if not run_rec(r):
            fails[fam_of[i] + ":" + r["kind"]] = fails.get(fam_of[i] + ":" + r["kind"], 0) + 1
    prim.MUT = set()
    tot = sum(fails.values())
    report[mname] = (tot, fails)
    print(f"{mname:14s} {tot:6d}", dict(sorted(fails.items(), key=lambda kv: -kv[1])[:6]))
    ok_all &= tot >= 10
print("mutants all >= 10:", ok_all)
fam_counts = {}
for fm, r in zip(fam_of, recs):
    fam_counts[fm] = fam_counts.get(fm, 0) + 1
print(fam_counts)
s = json.dumps({"seed": SEED, "records": recs})
print("size MB", len(s) / 1e6)
import collections; sz=collections.Counter()
for fm,r in zip(fam_of,recs): sz[fm]+=len(json.dumps(r))
print(sz.most_common(8))
if len(s) > 15e6:
    sys.exit("refusing: file > 15 MB")
if not ok_all or base_fail:
    print("WARNING: would refuse to write")
open(OUT, "w").write(s)
json.dump({"fam": fam_of}, open(OUT + ".fam.json", "w"))
