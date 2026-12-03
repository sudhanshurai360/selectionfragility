"""Adversarial + wide-range test vectors. Writes cases.bin (lens int64, values float64) and expected.bin
(math.fsum results), and checks a subset against Fraction."""
import math, struct, sys
from fractions import Fraction
import numpy as np

rng = np.random.default_rng(20261121)
cases = []


def add(x):
    cases.append(np.asarray(x, float))


ns = [1, 2, 3, 7, 16, 100, 254, 255, 256, 257, 1000, 4094, 5000, 20000, 60000]
gens = [
    lambda n: rng.normal(0.1, 1, n),
    lambda n: np.round(rng.uniform(-3, 3, n), 1),
    lambda n: rng.normal(size=n) * 10.0 ** rng.integers(-30, 31, n),
    lambda n: rng.normal(size=n) * 10.0 ** rng.integers(-300, 290, n),
    lambda n: (lambda x: np.concatenate([x, -x]))(rng.normal(size=n // 2) * 1e16) + rng.normal(size=2 * (n // 2)) if n >= 2 else rng.normal(size=n),
    lambda n: rng.integers(-5, 6, n) * 2.0 ** -1074,
    lambda n: np.where(rng.random(n) < .5, 1.0, -1.0) * 2.0 ** rng.integers(-1074, 900, n).astype(float),
    lambda n: (0.99 ** (n - np.arange(1, n + 1))) * (1 + rng.random(n)),                     # decaying weights * loss
    lambda n: (0.9 ** (n - np.arange(1, n + 1))) * rng.normal(size=n),                       # faster decay, mixed sign
    lambda n: (0.99 ** (n - np.arange(1, n + 1))) * (rng.normal(size=n) * 10.0 ** rng.uniform(-100, 100, n)),  # E21 extremes
    lambda n: rng.normal(size=n) * 2.0 ** rng.uniform(-1074, 665, n),                       # full E21 product range
    lambda n: (lambda x: np.concatenate([x, -x]))(rng.normal(size=n // 2) * 1e100)[:n] + rng.normal(size=2 * (n // 2)) * 1e-300 if n >= 2 else rng.normal(size=n),
]
for g in gens:
    for n in ns:
        for _ in range(12 if n <= 1000 else 2):
            x = g(n)
            if x.size == n:
                add(x)
# half-ulp ties (three-term) padded with zeros / tiny opposite pairs to reach various n
for _ in range(1500):
    a = rng.normal() * 2.0 ** int(rng.integers(-900, 600)); u = math.ulp(a) / 2; s = rng.choice([1.0, -1.0])
    core = [a, u, s * u * 2.0 ** -70]
    pad = int(rng.choice([0, 300, 5000]))
    x = np.array(core + [0.0] * pad); rng.shuffle(x); add(x)
for _ in range(500):  # ties with exact pair cancellations hiding the tie
    a = rng.normal() * 2.0 ** int(rng.integers(-200, 200)); u = math.ulp(a) / 2
    big = rng.normal(size=200) * 2.0 ** 300
    x = np.concatenate([[a, u], big, -big]); rng.shuffle(x); add(x)
# same-sign near-max (sigma one exponent too small family)
for k in range(8, 17):
    for n in (2 ** k - 2, 3 * 2 ** (k - 2)):
        for m in (2.0 ** 40, 1.7e12, 2.0 ** -1000, 3.3e-250):
            add(-(m * (1 - rng.random(n) * 2.0 ** -20)))
# signed zeros, exact-zero results
add([-0.0]); add([-0.0] * 256); add([0.0, -0.0] * 200)
for n in (2, 256, 5000):
    x = rng.normal(size=n // 2) * 10.0 ** rng.integers(-300, 300, n // 2); add(np.concatenate([x, -x[::-1]]))
# near the GGE top fallback and near the rescale trigger (plain path only: a + b <= 1022)
for n in (300, 5000):
    M = (n + 1).bit_length()
    for top in (1022 - M, 1022 - M - 1, 960, 930, 900):
        x = rng.normal(size=n) * 2.0 ** (top - 4) ; x[0] = 2.0 ** top * 0.9999; add(x)
        x2 = x.copy(); x2[1:] *= 2.0 ** -1000; add(x2)
# subnormal-boundary windows
for n in (300, 5000):
    add(rng.integers(-2 ** 52, 2 ** 52, n) * 2.0 ** -1074)
    add(rng.integers(-2 ** 52, 2 ** 52, n) * 2.0 ** -1074 + rng.normal(size=n) * 2.0 ** -1000)

# wide-range near-midpoint family: A + ulp(A)/2 + (decaying d, -d pairs) + eps; only eps decides the rounding
for n in (300, 5000, 60000):
    for _ in range(8 if n < 60000 else 3):
        A = rng.normal() * 2.0 ** int(rng.integers(-50, 50)); h = math.ulp(A) / 2
        m = (n - 3) // 2
        d = (0.99 ** np.arange(m)) * rng.normal(size=m) * abs(A) * 2.0 ** -int(rng.integers(0, 30))
        eps = rng.choice([1.0, -1.0, 0.0]) * 2.0 ** int(rng.integers(-1074, -900))
        x = np.concatenate([[A, h], d, -d, [eps]]); rng.shuffle(x); add(x)
        x2 = np.concatenate([[A, -h], d, -d[::-1], [eps]]); rng.shuffle(x2); add(x2)
with open("cases.bin", "wb") as f:
    f.write(struct.pack("<q", len(cases)))
    for x in cases:
        f.write(struct.pack("<q", x.size)); f.write(x.astype("<f8").tobytes())
exp = np.array([math.fsum(x.tolist()) + 0.0 for x in cases])
exp.astype("<f8").tofile("expected.bin")
# Fraction cross-check of fsum on a subset (every 7th case, n <= 20000)
bad = 0; nf = 0
for i, x in enumerate(cases):
    if i % 7 == 0 and x.size <= 20000:
        nf += 1
        fr = float(sum((Fraction(v) for v in x.tolist()), Fraction(0))) + 0.0
        bad += fr.hex() != exp[i].hex()
print(len(cases), "cases;", nf, "Fraction-checked, fsum mismatches:", bad, "; total elements", sum(x.size for x in cases))
