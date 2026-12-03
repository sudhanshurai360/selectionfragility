"""Dry-run 3b primitives written from PARITY.md 8.1 + 8.7 (DRAFT 5) text only.

Mutants are selected with the private module variable MUT (a set of names); MUT is empty in normal use.
"""
import math
import numpy as np

_MARGIN_REL_FLOOR = 1e-12          # value read from R .MARGIN_REL_FLOOR (0x1.19799812dea11p-40)
_ALL_ZERO_MSG = "weights are all zero; at least one period must carry positive weight."
MUT = set()                        # mutant switches (generator only)
_PASSES = [0]                      # private pass counter (extraction passes of the last top-level S call)


def _p2(k):
    return float.fromhex(f"0x1p{k}")


def _frexp_e(m):
    if not (m > 0):
        raise RuntimeError("internal: _frexp_e needs m > 0")
    return math.frexp(m)[1]


def _ceil_log2(m):
    """8.7.2: b = e - 1 when m is a power of two (mantissa 0.5), else e."""
    f, e = math.frexp(m)
    if "b_mut" in MUT and f != 0.5:
        return e - 1
    return e - 1 if f == 0.5 else e


def _a_of(n):
    if "b_mut" in MUT:                 # the b mutant moves a too (as in R, where a = b(n + 2))
        return _ceil_log2(float(n + 2))
    return (n + 1).bit_length()


def _check_point(k):
    return k in (2, 3, 4) or (k & (k - 1)) == 0


def _msum_port(xs, halfeven=True):
    """CPython math_fsum port (used only for the 'no half-even' mutant and to self-check the R port)."""
    p = []
    for x in xs:
        i = []
        for y in p:
            if abs(x) < abs(y):
                x, y = y, x
            hi = x + y
            lo = y - (hi - x)
            if lo != 0.0:
                i.append(lo)
            x = hi
        p = i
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
        if halfeven and n > 0 and ((lo < 0.0 and p[n - 1] < 0.0) or (lo > 0.0 and p[n - 1] > 0.0)):
            y = lo * 2.0
            x = hi + y
            yr = x - hi
            if y == yr:
                hi = x
    return hi


def _combine(totals):
    if "no_halfeven" in MUT:
        return _msum_port(totals, halfeven=False)
    return math.fsum(totals)


def _extract(p, M):
    p = p.copy()
    totals = []
    while True:
        mu = float(np.max(np.abs(p)))
        if mu == 0.0:
            break
        k = len(totals)
        if k >= 2 and _check_point(k) and "no_exit" not in MUT:
            beta = mu * _p2(M - 8 if "beta_mut" in MUT else M)
            lo = _combine(totals + [-beta])
            hi = _combine(totals + [beta])
            if lo == hi:
                return lo
        if "one_pass" in MUT and k == 1:
            totals.append(float(np.add.reduce(p)))
            break
        b = _ceil_log2(mu)
        sigma = _p2(M + b - (1 if "sigma_mut" in MUT else 0))
        q = (sigma + p) - sigma
        totals.append(float(np.add.reduce(q)))
        _PASSES[0] += 1
        p = p - q
    return _combine(totals)


def _xsum(x, *, _branch=None):
    x = np.asarray(x, dtype=np.float64)
    n = x.size
    if n == 0:
        return 0.0
    ax = np.abs(x)
    m = float(np.max(ax))
    if math.isnan(m):
        return math.nan
    if math.isinf(m):
        hp, hn = bool(np.any(x == math.inf)), bool(np.any(x == -math.inf))
        if hp and hn:
            return math.nan
        return math.inf if hp else -math.inf
    if m == 0.0:
        return 0.0
    a = _a_of(n)
    b = _ceil_log2(m)
    if a + b > 1022:
        return _xsum(x * _p2(-64), _branch=_branch) * _p2(64)
    br = _branch or ("fsum" if n < 256 else "extract")
    _PASSES[0] = 0
    if br == "fsum":
        return math.fsum(x.tolist())
    return _extract(x, a)


def _scale_weights(w):
    w = np.asarray(w, dtype=np.float64)
    m = float(np.max(np.abs(w))) if w.size else 0.0
    if not (m > 0):
        raise ValueError(_ALL_ZERO_MSG)
    if "no_h2" in MUT:
        return w.copy()
    e = _frexp_e(m)
    k = (-e) if "half_scale" in MUT else (1 - e)
    if k <= 1023:
        return w * _p2(k)
    return (w * _p2(1023)) * _p2(k - 1023)


def _xmean(x):
    x = np.asarray(x, dtype=np.float64)
    return _xsum(x) / x.size


def _xwmean(x, u, su):
    return _xsum(np.asarray(x, dtype=np.float64) * u) / su


def _xvar(x):
    x = np.asarray(x, dtype=np.float64)
    n = x.size
    m = _xmean(x)
    d = x - m
    sdd = _xsum(d * d)
    if sdd == math.inf:
        return math.inf
    sd = _xsum(d)
    return max(0, sdd - (sd * sd) / n) / (n - 1)


def _xmedian(x):
    s = np.sort(np.asarray(x, dtype=np.float64), kind="stable")
    n = s.size
    h = n // 2
    r = float(s[h]) if n % 2 else float((s[h - 1] + s[h]) / 2.0)
    if r == 0 and "median_nozero" not in MUT:
        r = 0.0
    return r


def _breakdown_number_core(la, lb, w, *, _search="evt"):
    la = np.asarray(la, dtype=np.float64)
    lb = np.asarray(lb, dtype=np.float64)
    T = la.size
    u = _scale_weights(w)
    c = u * (lb - la)
    M = _xsum(c)
    scale = (_xmean(np.abs(la)) + _xmean(np.abs(lb))) / 2.0
    wscale = _xmean(w) if "wscale_raw" in MUT else _xmean(u)
    F = _MARGIN_REL_FLOOR
    if "no_kexit" not in MUT:
        if M <= 0 or M / T <= (F * scale) * wscale:
            return 0, []
    elif M <= 0:
        return 0, []
    order = np.argsort(-c, kind="stable")
    cs = c[order]
    P = int(np.count_nonzero(cs > 0))
    if "tauA" in MUT:
        tau = (F * scale) * (T * wscale)
    elif "tauB" in MUT:
        tau = F * ((scale * T) * wscale)
    else:
        tau = ((F * scale) * T) * wscale
    cache = {}

    if "rounded_sub" in MUT:
        run = [M]
        for j in range(1, P + 1):
            run.append(run[-1] - cs[j - 1])

    def R(j):
        if j not in cache:
            cache[j] = run[j] if "rounded_sub" in MUT else _xsum(cs[j:])
        return cache[j]

    def ok(j):
        return R(j) < tau if "lt" in MUT else R(j) <= tau

    def bisect(lo, hi):
        while lo < hi:
            mid = (lo + hi) // 2
            if ok(mid):
                hi = mid
            else:
                lo = mid + 1
        return lo

    if _search == "bisect":
        k = bisect(1, P)
    else:
        suf = np.cumsum(cs[::-1])[::-1]
        est = np.append(suf, 0.0)          # est[j] estimates R_j = S(cs[j:]); est[T] = 0
        cand = np.nonzero(est[1:P + 1] <= tau)[0]
        j0 = int(cand[0]) + 1 if cand.size else P
        if ok(j0):
            hi, step = j0, 1
            lo = None
            while hi > 1:
                j = max(1, j0 - step)
                if ok(j):
                    hi = j
                    step *= 2
                else:
                    lo = j + 1
                    break
            k = 1 if hi == 1 else bisect(lo, hi)
        else:
            lo, step = j0 + 1, 1
            while True:
                j = min(P, j0 + step)
                if ok(j):
                    hi = j
                    break
                lo = j + 1
                step *= 2
            k = bisect(lo, hi)
    return k, [int(i) for i in order[:k]]
