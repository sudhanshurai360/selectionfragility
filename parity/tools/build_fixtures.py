"""Build parity/fixtures/panels.json from captured panels, with expected outputs agreed by both
languages.

Usage (from the Python repo root):
  PYTHONPATH=src python parity/tools/build_fixtures.py <captured_R.json> <captured_Py.json> <R package dir>

Steps: select panels (every R-test panel; every Python-test panel, capped at 60 evenly spaced per
simulation-heavy test file), compute outputs fresh in Python (sf_parity.py) and in R
(run_compute.R + sf_parity.R), and require exact agreement (to sf_parity.REL_TOL); any disagreement
aborts the build. A brute-force k* oracle (oracle_kstar) independently checks every T<=12 panel.
"""
import collections, gzip, json, math, os, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import sf_parity  # noqa: E402

# 3b (steps 3-4) made every summation and the variance exact in both languages, so there are no pending
# items left: every non-random field must agree exactly to sf_parity.REL_TOL (1e-12), and the build
# aborts on any disagreement. The only sub-1e-12 difference is the qt/qnorm-vs-scipy critical value.
CAP_PER_FILE = 60


ORACLE_MAX_T = 12
MARGIN_REL_FLOOR = 1e-12


def oracle_kstar(la, lb, w):
    """Independent brute-force k*: the fewest periods whose deletion leaves the champion's weighted
    margin over the rival at or below the package's degeneracy floor (k = 0 if it already is).
    Exact sums (math.fsum) and an exhaustive search over subsets, so it does not share the
    packages' estimate-then-verify algorithm. Feasible for T <= ORACLE_MAX_T.

    Weights are scaled to max|u| in [1, 2) first (H2, parity/PARITY.md 8.7.2), reimplemented here with
    math.ldexp so the oracle stays independent of the package's _scale_weights: without this a subnormal
    weight (e.g. 1e-310) times a tiny loss underflows to 0 and the margin falsely reads degenerate --
    exactly the panels step 3 resolves. ldexp(wt, 1-e) lifts a subnormal into the normal range with no
    loss and no overflow in the scale factor."""
    import itertools, math
    T = len(w)
    m = max(abs(float(x)) for x in w)
    u = [math.ldexp(float(x), 1 - math.frexp(m)[1]) for x in w] if m > 0 else [float(x) for x in w]
    c = [ui * (b - a) for a, b, ui in zip(la, lb, u)]
    M = math.fsum(c)
    scale = (math.fsum(abs(x) for x in la) / T + math.fsum(abs(x) for x in lb) / T) / 2.0
    wscale = math.fsum(u) / T
    if M <= 0 or M / T <= MARGIN_REL_FLOOR * scale * wscale:
        return 0
    thr = MARGIN_REL_FLOOR * scale * T * wscale
    for k in range(1, T + 1):
        for S in itertools.combinations(range(T), k):
            if M - math.fsum(c[i] for i in S) <= thr:
                return k
    return T


def select(panels):
    by_src = collections.defaultdict(list)
    for i, p in enumerate(panels):
        by_src[p["src"]].append(i)
    keep = []
    for src, idx in by_src.items():
        if src.startswith("R:") or len(idx) <= CAP_PER_FILE:
            keep += idx
        else:
            step = len(idx) / CAP_PER_FILE
            keep += [idx[int(j * step)] for j in range(CAP_PER_FILE)]
    return sorted(set(keep))


def load_capture(path):
    rows = json.load(open(path))
    for r in rows:
        r["src"] = r["src"][0] if isinstance(r["src"], list) else r["src"]
        r["models"] = list(r["models"])
        r["weights"] = [float(x) for x in r["weights"]]
        r["losses"] = {m: [float(x) for x in r["losses"][m]] for m in r["models"]}
    return rows


def main(cap_r, cap_py, r_pkg):
    allp = load_capture(cap_r) + load_capture(cap_py)
    keep = select(allp)
    panels = [dict(allp[i], id=f"p{n:04d}") for n, i in enumerate(keep)]
    py_out = [sf_parity.compute(p) for p in panels]
    with tempfile.TemporaryDirectory() as td:
        pin, rout = os.path.join(td, "panels.json"), os.path.join(td, "r_out.json")
        json.dump(panels, open(pin, "w"))
        subprocess.run(["Rscript", os.path.join(HERE, "run_compute.R"), r_pkg, pin, rout], check=True)
        r_out = json.load(open(rout))
    assert len(r_out) == len(py_out) == len(panels)
    oracle_bad, n_oracle = [], 0
    for p, po in zip(panels, py_out):
        brv = po.get("breakdown_vs_rivals")
        if len(p["weights"]) > ORACLE_MAX_T or not isinstance(brv, dict) or sf_parity.ERROR_KEY in brv:
            continue
        champ = po["pooled_winner"]
        for m, res in brv.items():
            n_oracle += 1
            k = oracle_kstar(p["losses"][champ], p["losses"][m], p["weights"])
            if k != res["k"]:
                oracle_bad.append((p["id"], champ, m, res["k"], k))
    if oracle_bad:
        for b in oracle_bad[:20]:
            print("ORACLE MISMATCH (id, champion, rival, package k*, brute-force k*):", b)
        sys.exit(f"{len(oracle_bad)} k* values differ from the brute-force oracle -- fixture NOT written.")
    print(f"brute-force oracle: {n_oracle} champion-vs-rival k* values checked on panels with T <= {ORACLE_MAX_T}, all agree")
    bad = []
    for p, ro, po in zip(panels, r_out, py_out):
        for path, kind, e, a in sf_parity.compare(ro, po):
            bad.append((p["id"], p["src"], path, kind, e, a))
        p["expected"] = ro
    if bad:
        for b in bad[:20]:
            print("DISAGREE:", b)
        sys.exit(f"{len(bad)} unexplained R/Python disagreements -- fixture NOT written.")
    dest = os.path.join(HERE, "..", "fixtures", "panels.json")
    os.makedirs(os.path.dirname(dest), exist_ok=True)
    sf_parity.write_env()   # the stored values are exact only under these library versions
    payload = {"format": 2, "rel_tol": sf_parity.REL_TOL, "panels": panels}
    # One panel per line (sf_parity.write_json_lines); allow_nan=False there: a stray NaN/Infinity
    # would be invalid JSON for R's parser.
    sf_parity.write_json_lines(dest, payload, line_keys=("panels",), sort_keys=True)
    print(f"wrote {len(panels)} panels to {os.path.normpath(dest)}")


if __name__ == "__main__":
    main(*sys.argv[1:4])
