"""Independent reference primitives for parity/fixtures/primitives.json (PARITY.md 8.1, 8.7.1-8.7.3, 8.7.5).

Two layers, neither importing the package:

* The REFERENCE (S, frexp_e, pow2, scale_weights, mean, var, median, wmean, kstar): S is the exact rational
  sum (Fraction) rounded once, half-even, with 8.1's rescale rule; k* is a linear scan of exactly rounded
  remainders. Everything else is 8.1's formulas in IEEE double on top of S.
* The MODEL (model_S, model_kstar, ...): the normative extraction algorithm with its certified-exit schedule
  (8.7.1 items 3-4) and the estimate-then-verify k* search (8.7.3), with mutant switches. The generator uses
  the model only for the mutant check; the unmutated model must equal the reference on every record.
"""
import math
from fractions import Fraction

import numpy as np

FLOOR = 1e-12  # _MARGIN_REL_FLOOR / .MARGIN_REL_FLOOR
ZERO_MSG = "weights are all zero; at least one period must carry positive weight."


# ------------------------------------------------------------------ exact helpers (reference)
def pow2(k):
    """2^k as an exact double, k a whole number in -1074..1023 (from exact rationals, not fromhex)."""
    if not isinstance(k, int) or isinstance(k, bool) or not (-1074 <= k <= 1023):
        raise RuntimeError("selectionfragility internal error: pow2 needs a whole k in -1074..1023")
    return float(Fraction(2) ** k)  # exactly representable, so the correctly rounded value is exact


_TWO1074 = 1 << 1074
P2_64 = pow2(64)
P2_M64 = pow2(-64)


def frexp_e(m):
    """frexp exponent e of a finite m > 0 (m = f * 2^e, f in [0.5, 1)), from the exact rational value."""
    if not (m > 0) or math.isinf(m):
        raise RuntimeError("selectionfragility internal error: frexp_e needs a finite m > 0")
    num, den = float(m).as_integer_ratio()  # den is a power of two
    # floor(log2 m) = bitlen(num) - 1 - log2(den), exactly (num odd or den == 1)
    return num.bit_length() - (den.bit_length() - 1)


def ceil_log2(m):
    """ceil(log2 m): e - 1 when m is a power of two, else e."""
    e = frexp_e(m)
    return e - 1 if Fraction(m) == Fraction(2) ** (e - 1) else e


def _exact_round(xs):
    """Correctly rounded (half-even) value of the exact rational sum of the finite doubles xs; zero is +0.0."""
    # Every finite double is an integer multiple of 2^-1074, so the exact sum is tot / 2^1074 with tot an
    # integer (the Fraction sum over a common denominator, without per-term gcds).
    tot = 0
    for v in xs:
        num, den = float(v).as_integer_ratio()
        tot += num * (_TWO1074 // den)
    if tot == 0:
        return 0.0
    return float(Fraction(tot, _TWO1074))  # Fraction.__float__ is n / d, correctly rounded half-even


def S(x):
    """The exact sum S(x) of 8.1 / 8.7.1 (input checks, rescale trigger, exact rounding)."""
    x = [float(v) for v in x]
    n = len(x)
    if n == 0:
        return 0.0
    if any(math.isnan(v) for v in x):
        return math.nan
    hp, hn = math.inf in x, -math.inf in x
    if hp and hn:
        return math.nan
    if hp:
        return math.inf
    if hn:
        return -math.inf
    m = max(abs(v) for v in x)
    if m == 0:
        return 0.0
    a = (n + 1).bit_length()
    if a + ceil_log2(m) > 1022:  # rescaled path: exact sum of the IEEE-scaled elements, times 2^64
        return _exact_round([v * P2_M64 for v in x]) * P2_64
    return _exact_round(x)


# ------------------------------------------------------------------ other reference primitives (8.1 in IEEE)
def scale_weights(w):
    w = [float(v) for v in w]
    m = max(abs(v) for v in w)
    if not (m > 0):
        raise ValueError(ZERO_MSG)
    k = 1 - frexp_e(m)
    if k <= 1023:
        f = pow2(k)
        return [v * f for v in w]
    f1, f2 = pow2(1023), pow2(k - 1023)
    return [(v * f1) * f2 for v in w]


def mean(x):
    return S(x) / len(x)


def var(x):
    x = [float(v) for v in x]
    n = len(x)
    m = mean(x)
    d = [v - m for v in x]
    ss = S([v * v for v in d])
    if ss == math.inf:
        return math.inf
    sd = S(d)
    return max(0.0, ss - (sd * sd) / n) / (n - 1)


def median(x):
    s = sorted(float(v) for v in x)  # stable ascending
    n = len(s)
    h = n // 2
    v = s[h] if n % 2 else (s[h - 1] + s[h]) / 2
    return 0.0 if v == 0 else v


def wmean(x, w):
    u = scale_weights(w)
    su = S(u)
    return S([float(a) * b for a, b in zip(x, u)]) / su


def kstar_parts(la, lb, w):
    la = [float(v) for v in la]
    lb = [float(v) for v in lb]
    T = len(la)
    u = scale_weights(w)
    c = [ui * (b - a) for ui, a, b in zip(u, la, lb)]
    M = S(c)
    scale = (mean([abs(v) for v in la]) + mean([abs(v) for v in lb])) / 2
    wscale = mean(u)
    tau = ((FLOOR * scale) * T) * wscale
    order = sorted(range(T), key=lambda i: -c[i])  # decreasing, stable (ties to the earliest period)
    cs = [c[i] for i in order]
    P = sum(1 for v in cs if v > 0)
    return dict(T=T, u=u, c=c, M=M, scale=scale, wscale=wscale, tau=tau, order=order, cs=cs, P=P)


def kstar(la, lb, w):
    """(k*, removed 0-based) by a linear scan of exactly rounded remainders R_j = S(cs[j:])."""
    d = kstar_parts(la, lb, w)
    M, T, scale, wscale, tau = d["M"], d["T"], d["scale"], d["wscale"], d["tau"]
    if M <= 0 or M / T <= (FLOOR * scale) * wscale:
        return 0, []
    cs, P = d["cs"], d["P"]
    for j in range(1, P + 1):
        if S(cs[j:]) <= tau:
            return j, list(d["order"][:j])
    raise AssertionError("no j with R_j <= tau (impossible: R_P <= 0 <= tau)")


# ================================================================== MODEL with mutant switches
# MUT is a dict of active mutant settings; empty = the normative algorithm.
MUT = {}
CHECK_FSUM = [False]  # when True, every model msum call is compared with math.fsum (port sanity check)


def _m_ceil_log2(m):
    f, e = math.frexp(m)
    if MUT.get("b_floor"):
        return e - 1
    return e - 1 if f == 0.5 else e


def msum(xs, half_even=True):
    """Port of CPython math_fsum for finite, non-overflowing input (incl. the half-even correction)."""
    p = []
    for x in xs:
        i = 0
        for y in p:
            if abs(x) < abs(y):
                x, y = y, x
            hi = x + y
            lo = y - (hi - x)
            if lo != 0.0:
                p[i] = lo
                i += 1
            x = hi
        del p[i:]
        if x != 0.0:
            p.append(x)
    n = len(p)
    hi = 0.0
    lo = 0.0
    if n > 0:
        n -= 1
        hi = p[n]
        while n > 0:
            x = hi
            n -= 1
            y = p[n]
            hi = x + y
            yr = hi - x
            lo = y - yr
            if lo != 0.0:
                break
        if half_even and n > 0 and ((lo < 0.0 and p[n - 1] < 0.0) or (lo > 0.0 and p[n - 1] > 0.0)):
            y = lo * 2.0
            x = hi + y
            yr = x - hi
            if y == yr:
                hi = x
    return hi


def _plain(xs):
    s = 0.0
    for v in xs:
        s += v
    return s


def _m_msum(xs, final=False):
    if MUT.get("plain_all") or (final and MUT.get("plain_final")):
        return _plain(xs)
    r = msum(xs, half_even=not MUT.get("msum_no_half_even"))
    if CHECK_FSUM[0]:
        assert r.hex() == math.fsum(xs).hex(), ("msum port", xs)
    return r


def _on_schedule(k):
    first = MUT.get("beta_first", 1)
    return k >= first and (k <= 4 or (k & (k - 1)) == 0)


def _beta_shift(k):
    sh = MUT.get("beta_shift", 0)
    if not sh:
        return 0
    where = MUT.get("beta_where", "all")
    if where == "all" or (where == "msum" and k >= 2) or where == k:
        return sh
    return 0


def _m_extract(x):
    n = x.size
    Mx = (n + 1).bit_length()
    p = x.copy()
    totals = []
    while True:
        mu = float(np.max(np.abs(p)))
        if mu == 0.0:
            break
        k = len(totals)
        if k and _on_schedule(k):
            beta = mu * pow2(Mx + _beta_shift(k))
            if k == 1 and not MUT.get("plain_all"):
                s_lo, s_hi = totals[0] - beta, totals[0] + beta  # two IEEE additions
            else:
                s_lo, s_hi = _m_msum(totals + [-beta]), _m_msum(totals + [beta])
            if s_lo == s_hi:
                return s_lo + 0.0, k
        b = _m_ceil_log2(mu)
        sigma = pow2(Mx + b - (1 if MUT.get("sigma_minus1") else 0))
        q = (sigma + p) - sigma
        p = p - q
        totals.append(float(np.add.reduce(q)))
        if MUT.get("one_pass"):
            return math.fsum([totals[0], float(np.add.reduce(p))]) + 0.0, 1
    k = len(totals)
    if k == 1:
        s = totals[0]
    elif k == 2 and not (MUT.get("plain_final") or MUT.get("plain_all")):
        s = totals[0] + totals[1]
    else:
        s = _m_msum(totals, final=True)
    return s + 0.0, k


def model_S(x):
    """8.7.1 extraction path at every n (R's path; Python's n >= 256 path)."""
    x = np.asarray(x, dtype=float).ravel()
    n = x.size
    if n == 0:
        return 0.0
    m = float(np.max(np.abs(x)))
    if math.isnan(m):
        return math.nan
    if math.isinf(m):
        hp, hn = bool(np.any(x == math.inf)), bool(np.any(x == -math.inf))
        return math.nan if (hp and hn) else (math.inf if hp else -math.inf)
    if m == 0.0:
        return 0.0
    if (n + 1).bit_length() + _m_ceil_log2(m) > 1022:
        return model_S(x * P2_M64) * P2_64
    return _m_extract(x)[0]


def model_pass_count(x):
    """Pass totals of model_S(x) on its own path (8.7.5's counter): the rescaled path counts the inner
    call; 0 for empty, all-zero or non-finite input."""
    x = np.asarray(x, dtype=float).ravel()
    if x.size == 0:
        return 0
    m = float(np.max(np.abs(x)))
    if not math.isfinite(m) or m == 0.0:
        return 0
    if (x.size + 1).bit_length() + _m_ceil_log2(m) > 1022:
        return model_pass_count(x * P2_M64)
    return _m_extract(x)[1]


def model_scale_weights(w):
    w = np.asarray(w, dtype=float)
    m = float(np.max(np.abs(w)))
    if not (m > 0):
        raise ValueError(ZERO_MSG)
    if MUT.get("no_h2"):
        return w.copy()
    e = math.frexp(m)[1]
    k = -e if MUT.get("scale_half") else 1 - e
    if k <= 1023:
        return w * pow2(k)
    return (w * pow2(1023)) * pow2(k - 1023)


def model_mean(x):
    x = np.asarray(x, dtype=float)
    return model_S(x) / x.size


def model_var(x):
    x = np.asarray(x, dtype=float)
    n = x.size
    m = model_mean(x)
    d = x - m
    ss = model_S(d * d)
    if ss == math.inf:
        return math.inf
    sd = model_S(d)
    return max(0.0, ss - (sd * sd) / n) / (n - 1)


def model_median(x):
    s = np.sort(np.asarray(x, dtype=float), kind="stable")
    n = s.size
    h = n // 2
    v = float(s[h]) if n % 2 else (float(s[h - 1]) + float(s[h])) / 2
    if v == 0.0 and not MUT.get("median_no_pos0"):
        v = 0.0
    return v


def model_wmean(x, w):
    u = model_scale_weights(w)
    su = model_S(u)
    return model_S(np.asarray(x, dtype=float) * u) / su


TAU_GROUPINGS = {
    None: lambda F, s, T, w: ((F * s) * T) * w,
    "g1": lambda F, s, T, w: (F * s) * (T * w),
    "g2": lambda F, s, T, w: (F * (s * T)) * w,
    "g3": lambda F, s, T, w: F * ((s * T) * w),
    "g4": lambda F, s, T, w: F * (s * (T * w)),
}


def model_kstar(la, lb, w):
    """8.7.3 k*: early exit, then estimate-then-verify (gallop + bisect), with mutant switches."""
    la = np.asarray(la, dtype=float)
    lb = np.asarray(lb, dtype=float)
    w = np.asarray(w, dtype=float)
    T = la.size
    u = model_scale_weights(w)
    c = u * (lb - la)
    M = model_S(c)
    scale = (model_mean(np.abs(la)) + model_mean(np.abs(lb))) / 2
    wscale = model_mean(w if MUT.get("wscale_raw") else u)
    if MUT.get("exit_regroup"):
        thr = FLOOR * (scale * wscale)
    else:
        thr = (FLOOR * scale) * wscale
    if M <= 0 or (not MUT.get("no_early_exit") and M / T <= thr):
        return 0, []
    tau = TAU_GROUPINGS[MUT.get("tau")](FLOOR, scale, T, wscale)
    order = np.argsort(-c, kind="stable")
    cs = c[order]
    P = int(np.count_nonzero(cs > 0))
    out = lambda k: (int(k), [int(i) for i in order[:k]])
    if MUT.get("rounded_sub"):  # today's loop: remainders by rounded subtraction from M
        s = M
        for j in range(1, P + 1):
            s -= float(cs[j - 1])
            if s <= tau:
                return out(j)
        return out(P)

    def le(j):
        r = model_S(cs[j:])
        return (r < tau) if MUT.get("lt") else (r <= tau)

    est = np.append(np.cumsum(cs[::-1])[::-1], 0.0)
    j0 = P
    for j in range(1, P + 1):
        if est[j] <= tau:
            j0 = j
            break
    if MUT.get("est_unverified"):
        return out(j0)
    if le(j0):
        if MUT.get("accept_j0"):
            return out(j0)
        hi, step, lo = j0, 1, None
        while hi > 1:
            cand = max(1, hi - step)
            if le(cand):
                hi = cand
                step *= 2
            else:
                lo = cand + 1
                break
        if lo is None:
            lo = 1
    else:
        lo, step = j0 + 1, 1
        hi = P
        while lo < P:
            cand = min(P, lo + step - 1)
            if le(cand):
                hi = cand
                break
            lo = cand + 1
            step *= 2
    while lo < hi:
        mid = (lo + hi) // 2
        if le(mid):
            hi = mid
        else:
            lo = mid + 1
    return out(lo)


# The mutant panel of 8.7.5 (name -> MUT settings) and the record kinds each can affect.
def mutant_table():
    S_KINDS = {"sum", "mean", "var", "wmean", "kstar"}
    t = {
        "sigma_exponent_minus1": ({"sigma_minus1": True}, S_KINDS),
        "b_e_minus1_for_non_powers": ({"b_floor": True}, S_KINDS),
        "msum_no_half_even": ({"msum_no_half_even": True}, S_KINDS),
        "one_pass_then_fsum_t1_rest": ({"one_pass": True}, S_KINDS),
        "plain_add_final_combine": ({"plain_final": True}, S_KINDS),
        "plain_add_all_combines": ({"plain_all": True}, S_KINDS),
        "median_no_pos0": ({"median_no_pos0": True}, {"median"}),
        "kstar_R_lt_tau": ({"lt": True}, {"kstar"}),
        "tau_(F*s)*(T*w)": ({"tau": "g1"}, {"kstar"}),
        "tau_(F*(s*T))*w": ({"tau": "g2"}, {"kstar"}),
        "tau_F*((s*T)*w)": ({"tau": "g3"}, {"kstar"}),
        "tau_F*(s*(T*w))": ({"tau": "g4"}, {"kstar"}),
        "exit_F*(s*w)": ({"exit_regroup": True}, {"kstar"}),
        "kstar_rounded_subtraction": ({"rounded_sub": True}, {"kstar"}),
        "kstar_no_early_exit": ({"no_early_exit": True}, {"kstar"}),
        "kstar_est_unverified": ({"est_unverified": True}, {"kstar"}),
        "kstar_accept_j0_unchecked": ({"accept_j0": True}, {"kstar"}),
        "scale_[0.5,1)": ({"scale_half": True}, {"scale_weights", "wmean", "kstar"}),
        "no_h2_scaling": ({"no_h2": True}, {"scale_weights", "wmean", "kstar"}),
        "wscale_raw_w": ({"wscale_raw": True}, {"kstar"}),
    }
    for sh, nm in ((-8, "beta*2^-8"), (-1, "beta/2")):
        for first in (1, 2):
            wheres = ["all", 1, 2, 3, 4, 8, 16, "msum"] if first == 1 else ["all", 2, 3, 4, 8, 16, "msum"]
            for wh in wheres:
                lab = f"{nm}@{wh if isinstance(wh, str) else 'count' + str(wh)}" + ("|first@2" if first == 2 else "")
                t[lab] = ({"beta_shift": sh, "beta_where": wh, "beta_first": first}, S_KINDS)
    return t
