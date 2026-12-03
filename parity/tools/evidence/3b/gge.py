"""Candidate exact-sum designs (Python). All return the correctly rounded sum (same bits as math.fsum).

GGE = global-grid extraction: every element is split, with its OWN sigma, into pieces aligned to a
fixed global grid of exponent windows E_g = -1074 + g*W, W = 52 - M, M = ceil(log2(n+2)).
Window g's pieces are integer multiples of 2^E_g bounded by (2^W + 1) 2^E_g, so the sum of the
<= n pieces in one window (in ANY order, any partial sum) is an integer multiple of 2^E_g below
n (2^W + 1) < 2^53: exact. Window totals are then combined with fsum/msum.
Pass count is <= ceil((52 + W) / W) + 1 regardless of the data's dynamic range.
"""
import math
import numpy as np

PASSES = [0]


def _b(m):
    f, e = math.frexp(m)
    return e - 1 if f == 0.5 else e


# ---------- today's plan (8.7.1): repeated ExtractVector, single global sigma per pass ----------
def xsum_rex(x):
    x = np.asarray(x, float); n = x.size
    if n == 0:
        return 0.0
    if n < 256:
        return math.fsum(x.tolist()) + 0.0
    p = x.copy(); M = (n + 1).bit_length(); taus = []
    while True:
        mu = float(np.max(np.abs(p)))
        if mu == 0.0:
            break
        sigma = float.fromhex(f"0x1p{M + _b(mu)}")
        q = (sigma + p) - sigma
        p = p - q
        taus.append(float(np.add.reduce(q)))
        PASSES[0] += 1
    return math.fsum(taus) + 0.0


# ---------- option 0: today's plan + certified early exit ----------
EE = [0]


def xsum_ee(x, check_from=2, small=256, betaexp=0):
    """Repeated ExtractVector; before a further pass, stop if RN(T - beta) == RN(T + beta), where T is the
    exact sum of the pass totals and beta = 2^M max|p| >= |sum p|. RN is monotone, so RN(x) equals it."""
    x = np.asarray(x, float); n = x.size
    if n == 0:
        return 0.0
    if n < small:
        return math.fsum(x.tolist()) + 0.0
    p = x.copy(); M = (n + 1).bit_length(); taus = []
    while True:
        mu = float(np.max(np.abs(p)))
        if mu == 0.0:
            break
        nt = len(taus)
        if nt >= check_from and (nt <= 3 or nt & (nt - 1) == 0):   # check at 2, 3, 4, 8, 16, ... pass totals
            beta = mu * float.fromhex(f"0x1p{M + betaexp}")
            lo = math.fsum(taus + [-beta]); hi = math.fsum(taus + [beta])
            if lo == hi:
                EE[0] += 1
                return lo + 0.0
        sigma = float.fromhex(f"0x1p{M + _b(mu)}")
        q = (sigma + p) - sigma
        p = p - q
        taus.append(float(np.add.reduce(q)))
        PASSES[0] += 1
    return math.fsum(taus) + 0.0


def xsum_rows_ee(P, check_from=2):
    """K-row form with the certified early exit per row."""
    P = np.array(P, dtype=float); K, n = P.shape
    out = np.zeros(K); parts = [[] for _ in range(K)]
    if n == 0:
        return out
    M = (n + 1).bit_length(); twoM = float.fromhex(f"0x1p{M}")
    done = np.zeros(K, bool)
    while True:
        mu = np.max(np.abs(P), axis=1)
        live = (mu > 0) & ~done
        if len(parts[0]) >= check_from or any(len(p) >= check_from for p in parts):
            for i in np.nonzero(live)[0]:
                if len(parts[i]) >= check_from:
                    b = float(mu[i]) * twoM
                    lo = math.fsum(parts[i] + [-b])
                    if lo == math.fsum(parts[i] + [b]):
                        out[i] = lo + 0.0; done[i] = True; P[i] = 0.0
            live &= ~done
        if not live.any():
            break
        f, e = np.frexp(np.where(live, mu, 1.0))
        e = np.where(f == 0.5, e - 1, e)
        sigma = np.where(live, np.ldexp(1.0, (M + e).astype(np.int64)), 0.0)[:, None]
        q = (sigma + P) - sigma
        P = P - q
        t = np.add.reduce(q, axis=1)
        PASSES[0] += 1
        for i in np.nonzero(live)[0]:
            parts[i].append(float(t[i]))
    for i in range(K):
        if not done[i]:
            out[i] = math.fsum(parts[i]) + 0.0
    return out


# ---------- option 1: hybrid, extract up to `cap` passes then fsum the rest ----------
def xsum_hybrid(x, cap=3):
    x = np.asarray(x, float); n = x.size
    if n == 0:
        return 0.0
    if n < 256:
        return math.fsum(x.tolist()) + 0.0
    p = x.copy(); M = (n + 1).bit_length(); taus = []
    for _ in range(cap):
        mu = float(np.max(np.abs(p)))
        if mu == 0.0:
            return math.fsum(taus) + 0.0
        sigma = float.fromhex(f"0x1p{M + _b(mu)}")
        q = (sigma + p) - sigma
        p = p - q
        taus.append(float(np.add.reduce(q)))
    if not np.any(p):
        return math.fsum(taus) + 0.0
    return math.fsum(taus + p.tolist()) + 0.0   # exact: taus + p sum exactly to x


# ---------- option 2: GGE ----------
_GTAB = {}


def _tables(W):
    t = _GTAB.get(W)
    if t is None:
        G = (1023 + 1074) // W + 2
        sig = np.array([0.0] + [float.fromhex(f"0x1p{-1074 + g * W + 53}") if -1074 + g * W + 53 <= 1023 else np.inf
                                for g in range(1, G)])
        t = _GTAB[W] = (G, sig)
    return t


def _windows(a, W):
    _, e = np.frexp(a)                     # 2^(e-1) <= a < 2^e; e = 0 for a = 0
    g = (e.astype(np.int64) + 1073) // W   # floor((floor(log2 a) + 1074) / W)
    g[a == 0] = 0
    return g


def xsum_gge(x, small=256):
    x = np.asarray(x, float); n = x.size
    if n == 0:
        return 0.0
    if n < small:
        return math.fsum(x.tolist()) + 0.0
    M = (n + 1).bit_length(); W = 52 - M
    G, sig = _tables(W)
    r = x.copy()
    a = np.abs(r)
    g = _windows(a, W)
    if np.isinf(sig[g.max()]):              # max|x| >= ~2^(970-W): unreachable under E21; exact fallback
        return xsum_rex(x)
    acc = np.zeros(G)
    while True:
        s = sig[g]
        q = (s + r) - s
        r = r - q
        acc += np.bincount(g, weights=q, minlength=G)   # exact: window-aligned, bounded
        PASSES[0] += 1
        if not r.any():
            break
        g = np.maximum(g - 1, 0)
    return math.fsum(acc[acc != 0].tolist()) + 0.0


def xsum_rows_gge(P):
    """Exact sum of each row of a K x n array (K-row form): one GGE over all rows, keyed (row, window)."""
    P = np.asarray(P, float); K, n = P.shape
    if n == 0:
        return np.zeros(K)
    M = (n + 1).bit_length(); W = 52 - M
    G, sig = _tables(W)
    r = P.ravel().copy()
    g = _windows(np.abs(r), W)
    if np.isinf(sig[g.max()]):
        return np.array([xsum_rex(row) for row in P])
    off = np.repeat(np.arange(K, dtype=np.int64) * G, n)
    acc = np.zeros(K * G)
    while True:
        s = sig[g]
        q = (s + r) - s
        r = r - q
        acc += np.bincount(g + off, weights=q, minlength=K * G)
        PASSES[0] += 1
        if not r.any():
            break
        g = np.maximum(g - 1, 0)
    acc = acc.reshape(K, G)
    return np.array([math.fsum(row[row != 0].tolist()) + 0.0 for row in acc])


def xsum_rows_rex(P):
    """Today's plan, K-row form (8.7.1)."""
    P = np.array(P, dtype=float); K, n = P.shape
    parts = [[] for _ in range(K)]
    M = (n + 1).bit_length()
    while True:
        mu = np.max(np.abs(P), axis=1)
        live = mu > 0
        if not live.any():
            break
        f, e = np.frexp(np.where(live, mu, 1.0))
        e = np.where(f == 0.5, e - 1, e)
        sigma = np.where(live, np.ldexp(1.0, (M + e).astype(np.int64)), 0.0)[:, None]
        q = (sigma + P) - sigma
        P = P - q
        t = np.add.reduce(q, axis=1)
        PASSES[0] += 1
        for i in np.nonzero(live)[0]:
            parts[i].append(float(t[i]))
    return np.array([math.fsum(p) + 0.0 for p in parts])


def xsum_rows_fsum(P):
    return np.array([math.fsum(r.tolist()) + 0.0 for r in np.asarray(P, float)])
