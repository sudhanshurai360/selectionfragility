"""Write tools/inputs/extra_calls.json: hand-written calls, in the encoding of ENCODING.md, that reach
code paths no recorded test call does. Found by planting bugs and seeing which survived:

- mcs()/model_confidence_set() with T equal to or below the block length (the block-shrinking
  branch and its warning);
- compare() on panels with non-uniform weights (the weight given to the appended period);
- fragility() with shock_periods on a panel whose k* is 0 (an empty `responsible` list);
- breakdown_number() on long, large-magnitude, decimal-quantised panels (compensated summation);
- winner_stability() with circular=FALSE (the moving-block bootstrap);
- compare() where weights flip the earlier periods' champion (positional and real labels);
- fragility() with a benchmark exactly at the winner's stability;
- load_loss_panel() on well-formed JSON missing a required key;
- pooled_winner()/selection_regret() with all-zero weights.

Deterministic: no randomness, so rebuilding gives the same file. build_cases.py merges these with
the recorded calls. Usage: python parity/tools/make_extra_calls.py
"""
import json
import os

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "inputs", "extra_calls.json")


def vec(values, t="double"):
    return {"$vec": {"type": t, "values": list(values)}}


def losses(d):
    return {"$list": [[m, vec(v)] for m, v in d.items()]}


def matrix(d):
    cols = list(d.values())
    return {"$matrix": {"nrow": len(cols[0]), "ncol": len(cols), "columns": cols, "colnames": list(d)}}


def panel(d, weights, labels):
    return {"$panel": {"losses": losses(d), "weights": vec(weights), "labels": vec(labels, "integer"),
                       "labels_are_positional": False}}


def series(n, a, b, c):
    """A fixed, irregular sequence: (a * i + b) mod c, scaled to [0, 1)."""
    return [((a * i + b) % c) / c for i in range(n)]


def main():
    calls = []

    def add(fn, **args):
        calls.append({"src": "extra", "fn": fn, "args": args})

    # mcs / model_confidence_set: T == block and T < block (block shrinking), and T just above it.
    for T, block in ((3, 3), (2, 3), (4, 4), (5, 3)):
        L = {"a": [1.0 + x for x in series(T, 7, 1, 11)], "b": [1.2 + x for x in series(T, 5, 3, 13)],
             "c": [1.5 + x for x in series(T, 3, 2, 7)]}
        add("mcs", L=matrix(L), B=200, block=block, seed=1)                 # mcs() takes a T x K matrix
        add("model_confidence_set", L=losses(L), B=200, block=block, seed=1)

    # compare() with non-uniform weights: the appended period's weight matters.
    a = [1.0 + x for x in series(13, 7, 1, 17)]
    b = [1.05 + x for x in series(13, 5, 2, 19)]
    c = [1.1 + x for x in series(13, 3, 4, 23)]
    for w_new, wscale in ((2.5, 1.0), (0.5, 3.0), (1.0, 0.25)):
        w = [wscale * (1.0 + (i % 3)) for i in range(12)]
        prev = panel({"a": a[:12], "b": b[:12], "c": c[:12]}, w, range(2001, 2013))
        curr = panel({"a": a, "b": b, "c": c}, w + [w_new], range(2001, 2014))
        add("compare", previous=prev, current=curr, n_perm=100, seed=0)

    # fragility() with shock_periods when k* is 0: identical models, and equal means.
    labels = vec(range(2001, 2011), "integer")
    same = [1.0 + x for x in series(10, 7, 1, 11)]
    add("fragility", L=losses({"a": same, "b": same}), labels=labels, shock_periods=vec([2003, 2007], "integer"),
        n_boot=20, seed=0)
    swapped = same[1:] + same[:1]          # a permutation: equal sums, so a zero margin
    add("fragility", L=losses({"a": same, "b": swapped}), labels=labels, shock_periods=vec([2003], "integer"),
        n_boot=20, seed=0)

    # breakdown_number() on long, large-magnitude, decimal-quantised panels.
    for T, base, margin in ((4000, 1e8, 0.001), (4000, 1e9, 0.0003), (2500, 1e7, 0.002)):
        la = [round(base + 1000 * x, 1) for x in series(T, 7919, 13, 9973)]
        lb = [round(v + margin * (1 if i % 2 else -1) + (margin if i == 0 else 0), 1) for i, v in enumerate(la)]
        add("breakdown_number", la=vec(la), lb=vec(lb), w=vec([1.0] * T))

    # winner_stability() with the moving-block (non-circular) bootstrap.
    L3 = {"a": [1.0 + x for x in series(15, 7, 1, 11)], "b": [1.02 + x for x in series(15, 5, 3, 13)],
          "c": [1.1 + x for x in series(15, 3, 2, 7)]}
    for block, seed in ((2, 0), (3, 1), (5, 2)):
        add("winner_stability", L=losses(L3), n_boot=50, block=block, seed=seed, circular=False)

    # All-zero weights.
    add("pooled_winner", L=losses(L3), w=vec([0.0] * 15))
    add("selection_regret", L=losses(L3), w=vec([0.0] * 15))
    add("decision_breakdown", L=losses(L3), w=vec([0.0] * 15))

    # Calls added later go below, so the ids of earlier cases do not move.

    # compare() where the weights flip the champion of the earlier periods (unweighted: b; weighted:
    # a), with positional labels and with real labels: the truncated champion must use the weights.
    fa = [1.0 + x / 50 for x in series(6, 7, 1, 11)] + [2.2 + x / 50 for x in series(6, 5, 3, 13)]
    fb = [1.5 + x / 50 for x in series(12, 3, 2, 7)]
    fw = [3.0] * 6 + [1.0] * 6
    for lab, positional in ((list(range(13)), True), (list(range(2001, 2014)), False)):
        def fpanel(n, w):
            return {"$panel": {"losses": losses({"a": (fa + [1.0])[:n], "b": (fb + [1.5])[:n]}), "weights": vec(w),
                               "labels": vec(lab[:n], "integer"), "labels_are_positional": positional}}
        add("compare", previous=fpanel(12, fw), current=fpanel(13, fw + [1.0]), n_perm=100, seed=0)

    # fragility() with a scalar benchmark exactly equal to the winner's stability (the boundary of
    # `fragile = stability < benchmark`). Stability is 34/50 in R and 40/50 in Python at this seed
    # until the shared random numbers land, so both boundaries are pinned.
    LF = {"ar1": [1, 0.98, 1.02, 1.01, 0.99, 1.03, 0.97, 1, 1.02, 0.98],
          "nbeats": [0.9, 0.88, 0.92, 0.91, 0.89, 0.93, 0.87, 0.9, 2.6, 0.88],
          "ets": [1.2, 1.18, 1.22, 1.21, 1.19, 1.23, 1.17, 1.2, 1.22, 1.18]}
    for bench in (0.68, 0.8):
        add("fragility", L=losses(LF), benchmark=bench, n_boot=50, seed=1)

    # load_loss_panel() on well-formed JSON with one required key missing: must be refused.
    full = {"losses": {"a": [1.1, 2.3, 0.7, 4.4], "b": [2.2, 3.1, 4.9, 5.2]}, "weights": [1, 1, 1, 1],
            "labels": ["1", "2", "3", "4"], "labels_are_positional": False}
    for drop in ("losses", "weights", "labels"):
        add("load_loss_panel", path={"$file_content": json.dumps({k: v for k, v in full.items() if k != drop})})

    # E21 (PARITY.md section 8.4), added after the 2026-11-20 audit: the magnitude caps at every
    # public entry point, so the combined suite (not only each language's native tests) guards them.
    # Exact doubles: JSON numbers are written with repr() and read exactly by jsonlite. Calls whose
    # result is seeded (bootstrap / MCS) appear only on the refusal side.
    import math
    INF = "Inf"                               # ENCODING.md: special numbers are strings
    CAP, UP = 1e100, math.nextafter(1e100, math.inf)
    FLOOR, LO = 1e-100, math.nextafter(1e-100, 0.0)
    EA = [1.0, 1.3, 1.1, 1.6, 1.2, 1.4, 1.05, 1.5, 1.25, 1.35, 1.15, 1.45]
    EB = [x + d for x, d in zip(EA, [0.5, 0.7, 0.4, 0.9, 0.6, 0.8, 0.45, 0.75, 0.55, 0.65, 0.5, 0.7])]
    ET = len(EA)

    def eL(a=EA):
        return losses({"a": a, "b": EB})

    det_L = ["pooled_winner", "decision_breakdown", "surprise_concentration", "concentration_share",
             "certified_tied_subset", "resolution_report", "mcb_bound", "minimum_detectable_edge",
             "significance_boundary", "selection_regret", "per_period_winner", "condorcet_winner",
             "condorcet_status"]
    seeded_L = {"winner_stability": dict(n_boot=20, seed=0), "fragility": dict(n_boot=20, seed=0),
                "pivot_agreement": dict(n_boot=20, seed=0), "identified": dict(reps=50, seed=0),
                "mcs_size": dict(reps=50, seed=0), "model_confidence_set": dict(B=50, seed=0)}
    # losses: exactly the cap (accepted), one ulp above it and minus that (refused)
    for v, accept_side in ((CAP, True), (UP, False), (-UP, False)):
        bad = [v] + EA[1:]
        for fn in det_L:
            add(fn, L=eL(bad))
        if not accept_side:
            for fn, kw in seeded_L.items():
                add(fn, L=eL(bad), **kw)
            add("mcs", L=matrix({"a": bad, "b": EB}), B=50, seed=0)
            add("breakdown_number", la=vec(bad), lb=vec(EB), w=vec([1.0] * ET))
            add("breakdown_number", la=vec(EA), lb=vec(bad), w=vec([1.0] * ET))
        add("loss_panel", data=eL(bad))
    # breakdown_number: la is checked before lb; weights before finiteness
    add("breakdown_number", la=vec([UP] + EA[1:]), lb=vec([UP] + EB[1:]), w=vec([1.0] * ET))
    add("breakdown_number", la=vec([INF] + EA[1:]), lb=vec(EB), w=vec([UP] + [1.0] * (ET - 1)))
    # an infinite loss gets the non-finite message, not the magnitude one
    for fn in ("pooled_winner", "decision_breakdown"):
        add(fn, L=eL([INF] + EA[1:]))
    add("mcs", L=matrix({"a": [INF] + EA[1:], "b": EB}), B=50, seed=0)
    add("breakdown_number", la=vec(["-Inf"] + EA[1:]), lb=vec(EB), w=vec([1.0] * ET))

    det_w = ["pooled_winner", "decision_breakdown", "concentration_share", "certified_tied_subset",
             "resolution_report", "mcb_bound", "minimum_detectable_edge", "significance_boundary",
             "selection_regret"]
    seeded_w = {"winner_stability": dict(n_boot=20, seed=0), "fragility": dict(n_boot=20, seed=0),
                "pivot_agreement": dict(n_boot=20, seed=0), "identified": dict(reps=50, seed=0),
                "mcs_size": dict(reps=50, seed=0)}
    # weights: uniform at the cap (accepted), one or all one ulp above it (refused)
    for w, accept_side in (([CAP] * ET, True), ([UP] + [1.0] * (ET - 1), False), ([UP] * ET, False)):
        for fn in det_w:
            add(fn, L=eL(), w=vec(w))
        if not accept_side:
            for fn, kw in seeded_w.items():
                add(fn, L=eL(), w=vec(w), **kw)
        add("breakdown_number", la=vec(EA), lb=vec(EB), w=vec(w))
        add("loss_panel", data=eL(), weights=vec(w))
    # the tiny-weight floor: only where n_eff is computed, and only on the LARGEST weight
    res_fns = ("resolution_report", "mcb_bound", "minimum_detectable_edge", "significance_boundary")
    for w in ([FLOOR] * ET, [LO] * ET, [FLOOR] * 4 + [1e-300] * (ET - 4), [1e-200] * ET):
        for fn in res_fns:
            add(fn, L=eL(), w=vec(w))
        add("pooled_winner", L=eL(), w=vec(w))
        add("loss_panel", data=eL(), weights=vec(w))
    # scale-free uniformity: tiny but non-uniform weights are not uniform
    tiny_nu = [1e-9] * (ET - 1) + [5e-9]
    for fn, kw in (("identified", dict(reps=50, seed=0)), ("mcs_size", dict(reps=50, seed=0))):
        add(fn, L=eL(), w=vec(tiny_nu), **kw)
        add(fn, L=eL(), w=vec([-1.0] * ET), **kw)          # uniform but negative: refused
        add(fn, L=eL(), w=vec([1.0] * (ET - 2)), **kw)     # uniform but the wrong length: refused
    add("certified_tied_subset", L=eL(), w=vec(tiny_nu))
    # saved panels holding over-cap values are refused on load
    for key, val in (("weights", [UP] + [1.0] * (ET - 1)), ("losses", {"a": [UP] + EA[1:], "b": EB})):
        doc = {"losses": {"a": EA, "b": EB}, "weights": [1.0] * ET, "labels": [str(i) for i in range(ET)],
               "labels_are_positional": False}
        doc[key] = val
        add("load_loss_panel", path={"$file_content": json.dumps(doc)})
    # compare() with every weight at the cap (the churn weight is a computed mean; clamped to max(w))
    def cpanel(n):
        return {"$panel": {"losses": losses({"a": EA[:n], "b": EB[:n]}), "weights": vec([CAP] * n),
                           "labels": vec(list(range(n)), "integer"), "labels_are_positional": True}}
    add("compare", previous=cpanel(ET - 2), current=cpanel(ET), n_perm=50, seed=0)

    # E21 accept side at exactly the cap, added after the hardening review (2026-11-20): a boundary bug that
    # refuses 1e100 itself must fail the combined suite. Seeded functions are included: their values stay
    # known differences until phase 4, but a refusal changes the outcome's status, which the suite checks.
    cap_loss = [CAP] + EA[1:]
    add("breakdown_number", la=vec(cap_loss), lb=vec(EB), w=vec([1.0] * ET))
    add("breakdown_number", la=vec(EA), lb=vec([CAP] + EB[1:]), w=vec([1.0] * ET))
    for fn, kw in seeded_L.items():
        add(fn, L=eL(cap_loss), **kw)
    add("mcs", L=matrix({"a": cap_loss, "b": EB}), B=50, seed=0)
    for fn, kw in seeded_w.items():
        add(fn, L=eL(), w=vec([CAP] * ET), **kw)

    def cap_panel(a, w):
        return {"$panel": {"losses": losses({"a": a, "b": EB}), "weights": vec(w),
                           "labels": vec(list(range(ET)), "integer"), "labels_are_positional": True}}
    add("report", panel=cap_panel(cap_loss, [1.0] * ET), seed=0)
    add("report", panel=cap_panel(EA, [CAP] * ET), seed=0)
    add("compare", previous=cap_panel(cap_loss, [1.0] * ET), current=cap_panel(cap_loss, [1.0] * ET),
        n_perm=50, seed=0)
    doc = {"losses": {"a": cap_loss, "b": EB}, "weights": [CAP] * ET, "labels": [str(i) for i in range(ET)],
           "labels_are_positional": False}
    add("load_loss_panel", path={"$file_content": json.dumps(doc)})

    # H1 (PARITY.md 8.6): certified_tied_subset on the pinned panels whose weights pass the uniformity test;
    # P1 and P2 are where replacing the weights by equal weights changes the subset.
    H1W = [1.0 + 1e-6, 1.0 - 1e-6, 1.0]
    for hl, off in (({"a": [4, 4, 3, 2, 3, 1, 1, 2, 4, 3, 2, 2], "b": [2, 2, 4, 0, 1, 2, 3, 2, 1, 0, 1, 0],
                      "c": [3, 2, 1, 2, 2, 2, 2, 3, 0, 0, 3, 4]}, 2),
                    ({"a": [3, 1, 4, 2, 1, 2, 4, 2, 0, 1, 4, 2], "b": [1, 4, 1, 1, 0, 4, 4, 1, 2, 1, 4, 4],
                      "c": [0, 1, 4, 1, 1, 4, 1, 4, 3, 0, 0, 0]}, 0),
                    ({"a": [2, 3, 3, 0, 4, 4, 4, 1, 2, 2], "b": [0, 1, 0, 0, 2, 1, 0, 4, 0, 1],
                      "c": [1, 2, 4, 0, 0, 1, 0, 0, 4, 1]}, 1),
                    ({"a": [3, 3, 0, 4, 4, 4, 4, 3], "b": [1, 4, 1, 2, 3, 3, 1, 2], "c": [2, 1, 1, 4, 1, 2, 0, 3]}, 1),
                    ({"a": [4, 2, 3, 1, 4, 3, 4, 0, 0, 0, 2, 2], "b": [2, 0, 0, 2, 0, 2, 0, 1, 0, 1, 2, 2]}, 1)):
        hT = len(hl["a"])
        add("certified_tied_subset", L=losses({m: [float(x) for x in v] for m, v in hl.items()}),
            w=vec([H1W[(i + off) % 3] for i in range(hT)]))

    os.makedirs(os.path.dirname(OUT), exist_ok=True)
    with open(OUT, "w") as f:
        json.dump({"format": 2, "calls": calls}, f, indent=0, allow_nan=False)
    print(f"wrote {len(calls)} extra calls to {OUT}")


if __name__ == "__main__":
    main()
