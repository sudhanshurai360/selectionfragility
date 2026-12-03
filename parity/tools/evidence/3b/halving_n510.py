import math, numpy as np
from fractions import Fraction as Fr
P2 = lambda k: float.fromhex(f"0x1p{k}")
def _b(m):
    f, e = math.frexp(m); return e - 1 if f == 0.5 else e
def ee(x, fac_exp=0, cf=1):
    p = np.array(x, float); n = p.size; M = (n + 1).bit_length(); taus = []
    while True:
        mu = float(np.max(np.abs(p)))
        if mu == 0.0: break
        nt = len(taus)
        if nt >= cf and (nt <= 4 or nt & (nt - 1) == 0):
            beta = mu * P2(M + fac_exp)
            lo = math.fsum(taus + [-beta]); hi = math.fsum(taus + [beta])
            if lo == hi: return lo + 0.0
        sigma = P2(M + _b(mu)); q = (sigma + p) - sigma; p = p - q
        taus.append(float(np.add.reduce(q)))
    return math.fsum(taus) + 0.0
n = 510; nv = n - 2
for cf in (0, 1, 2, 3):
    bad = {0: 0, -1: 0}; tot = 0
    for r in (0.31, 0.35, 0.4, 0.45, 0.49):
        v = P2(-89) + r * P2(-96)
        for k in range(2048):
            x1 = P2(-53) - nv * P2(-89) - k * P2(-96)
            x = [1.0, x1] + [v] * nv
            ex = float(sum((Fr(t) for t in x), Fr(0)))
            tot += 1
            for fe in (0, -1):
                bad[fe] += ee(x, fe, cf).hex() != ex.hex()
    print(f"n=510 family cf={cf}: total {tot}, beta wrong {bad[0]}, beta/2 wrong {bad[-1]}")
    M = 6; n2 = 2**M - 2; d = 2.0**-40; A = 2.0**60 * (1 + 2.0**-52); h = math.ulp(A) / 2
    x = [A, h, -48 * d] + [d] * (n2 - 3)
    ref = float(sum(Fr(t) for t in x))
    print(f"  [A,h,-48d]+{n2-3}x[d] cf={cf}: beta ok {ee(x,0,cf)==ref}, beta/2 ok {ee(x,-1,cf)==ref}")
