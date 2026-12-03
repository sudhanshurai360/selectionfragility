"""Shared parity logic for the Python side: compute every non-random statistic for a panel, and
compare two outputs with the tolerance rules in parity/PARITY.md.

Used by the parity test (tests/test_parity_panels.py) and by the audit tools in this folder, so
the test checks exactly what the audit checked. The R twin is parity/tools/sf_parity.R.
"""
import importlib
import math
import os
import warnings

import numpy as np

import selection_fragility as s

_res = importlib.import_module("selection_fragility.resolution")

REL_TOL = 1e-12          # agreed numbers, compared exactly to this bound (3b removed the pending items:
# B1/B5 margin and weighted-mean sums are now exact in both languages, and S18's exact variance makes
# constant-loss mde/significance_boundary exactly 0, so H17 is gone too). The only sub-1e-12 difference
# left is the qt/qnorm-vs-scipy critical value, well inside this bound.
ERROR_KEY = "$error"     # marks an error outcome in compute(); no package output has this key
SPECIAL = {"Inf": math.inf, "-Inf": -math.inf, "NaN": math.nan}


def _clean(x):
    if isinstance(x, (np.floating, float)):
        x = float(x)
        if math.isnan(x):
            return "NaN"
        if math.isinf(x):
            return "Inf" if x > 0 else "-Inf"
        return x
    if isinstance(x, np.bool_):
        return bool(x)
    if isinstance(x, np.integer):
        return int(x)
    if isinstance(x, dict):
        return {k: _clean(v) for k, v in x.items()}
    if isinstance(x, (list, tuple)):
        return [_clean(v) for v in x]
    return x


def _call(f):
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            return f()
    except Exception as e:  # an error is itself an output to compare
        return {ERROR_KEY: f"{type(e).__name__}: {e}"}


def compute(panel):
    """All non-random statistics for one panel {models, losses, weights}."""
    models = panel["models"]
    L = {m: np.asarray(panel["losses"][m], float) for m in models}
    w = np.asarray(panel["weights"], float)

    def db():
        k, opp, rem, ties = s.decision_breakdown(L, w, return_ties=True)
        return {"k": int(k), "opp": opp, "removed0": [int(i) for i in rem], "ties": list(ties)}

    def ppw():
        win, tied = s.per_period_winner(L, return_ties=True)
        return {"winner": win, "tied": list(tied)}

    def sc():
        d = s.surprise_concentration(L)
        return {"sci": d["sci"], "eff": d["eff_surprising_periods"], "hardest0": d["hardest"],
                "dmax": d["d_max_over_median"]}

    def rivals():
        champ = s.pooled_winner(L, w)
        out = {}
        for m in sorted(L):
            if m != champ:
                k, rem = s.breakdown_number(L[champ], L[m], w)
                out[m] = {"k": int(k), "removed0": [int(i) for i in rem]}
        return out

    def prop22():
        k = s.decision_breakdown(L, w)[0]
        return s.prop22_certifies(k, len(w))

    def frag():
        # Every non-random fragility() field (bootstrap fields dropped; n_boot small for speed).
        f = s.fragility(L, w, n_boot=20)
        return {k: v for k, v in f.items() if k not in ("winner_stability", "winner_freq", "screen", "fragile")}

    def edge():
        champ, rival, _diff, _se, mc, mr = _res._edge_components(L, w)
        oe = (mr - mc) / _res._scale(mc)
        return {"champion": champ, "binding_rival": rival, "observed_edge": oe,
                "resolved": bool(oe >= s.significance_boundary(L, w))}

    return _clean({
        "pooled_winner": _call(lambda: s.pooled_winner(L, w)),
        "per_period_winner": _call(ppw),
        "condorcet_winner": _call(lambda: s.condorcet_winner(L)),
        "condorcet_status": _call(lambda: s.condorcet_status(L)),
        "decision_breakdown": _call(db),
        "concentration_share": _call(lambda: s.concentration_share(L, w)),
        "mde": _call(lambda: s.minimum_detectable_edge(L, w)),
        "significance_boundary": _call(lambda: s.significance_boundary(L, w)),
        "mcb_bound": _call(lambda: s.mcb_bound(L, w)),
        "selection_regret": _call(lambda: s.selection_regret(L, w=w)),
        "surprise": _call(sc),
        "certified_tied_subset": _call(lambda: list(s.certified_tied_subset(L, w))),
        "edge": _call(edge),
        "breakdown_vs_rivals": _call(rivals),
        "prop22_on_kstar": _call(prop22),
        "fragility_deterministic": _call(frag),
    })


def _norm(x, unwrap=True):
    if isinstance(x, str) and x in SPECIAL:
        return SPECIAL[x]
    if unwrap and isinstance(x, list) and len(x) == 1 and not isinstance(x[0], (list, dict)):
        return _norm(x[0])
    return x


def compare(expected, actual, path="", in_list=False):
    """Return a list of (path, kind, expected, actual) differences. An error on one side and a
    value on the other is a difference; error message text is not compared here (the shared call
    cases compare it). A scalar equals a one-element list only as a whole value or a field's value
    (R writes a length-1 vector as a scalar), never as an element of a list: R never writes [[x]]
    for an atomic value, so [[12], [19]] is not [12, 19]."""
    out = []
    ee = isinstance(expected, dict) and ERROR_KEY in expected
    ea = isinstance(actual, dict) and ERROR_KEY in actual
    if ee or ea:
        if ee != ea:
            out.append((path, "error-vs-value", expected, actual))
        return out
    if isinstance(expected, dict) and isinstance(actual, dict):
        for k in sorted(set(expected) | set(actual)):
            sub = f"{path}.{k}" if path else k
            if (k in expected) != (k in actual):
                out.append((sub, "missing-field", expected.get(k), actual.get(k)))   # absent is not null
                continue
            out += compare(expected[k], actual[k], sub)
        return out
    e, a = _norm(expected, not in_list), _norm(actual, not in_list)
    if (isinstance(e, dict)) != (isinstance(a, dict)):
        return [(path, "type", e, a)]                  # a named collection never equals an unnamed one
    if isinstance(e, list) or isinstance(a, list):
        if e is None or a is None:
            return [(path, "null-vs-value", e, a)]     # null (or a missing field) is not an empty list
        if in_list and isinstance(e, list) != isinstance(a, list):
            return [(path, "type", e, a)]              # inside a list, a scalar is not a one-element list
        e = e if isinstance(e, list) else [e]
        a = a if isinstance(a, list) else [a]
        if len(e) != len(a):
            return [(path, "length", e, a)]
        for i, (x, y) in enumerate(zip(e, a)):
            out += compare(x, y, f"{path}[{i}]", in_list=True)
        return out
    if e is None or a is None:
        return [] if e is None and a is None else [(path, "null-vs-value", e, a)]
    if isinstance(e, bool) or isinstance(a, bool):
        if not (isinstance(e, bool) and isinstance(a, bool)):
            return [(path, "type", e, a)]              # a boolean equals only a boolean
        return [] if e == a else [(path, "bool", e, a)]
    if isinstance(e, (int, float)) and isinstance(a, (int, float)):
        e, a = float(e), float(a)
        if (math.isnan(e) and math.isnan(a)) or e == a:
            return []
        if math.isfinite(e) and math.isfinite(a) and abs(e - a) <= REL_TOL * max(abs(e), abs(a)) + 1e-300:
            return []
        return [(path, "number", e, a)]
    return [] if e == a else [(path, "value", e, a)]


# ------------------------------------------------------------------------------- build environment
# The fixtures hold numbers and messages that come partly from code outside the package (scipy's
# distribution functions; numpy's, CPython's, base R's and jsonlite's warning and error text), and
# their last bits can depend on the machine. So they are exact only under the versions
# and the architecture they were built with. The panel and case builders record both languages' in
# fixtures/env.json; each language's fixture tests run only under its own recorded environment
# (skipping with the reason otherwise), unless SF_PARITY_STRICT=1, which CI's parity jobs set so
# the tests always run there. The R twin of env_skip_reason is sf_env_skip_reason in sf_parity.R.
ENV_FILE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "fixtures", "env.json")
ENV_PACKAGES = ("numpy", "scipy", "pandas", "arch")


def current_env():
    """This Python's recorded environment: minor version, architecture, library versions."""
    import importlib.metadata
    import platform
    import sys
    env = {"python": "%d.%d" % sys.version_info[:2], "machine": platform.machine()}
    env.update({p: importlib.metadata.version(p) for p in ENV_PACKAGES})
    return env


def r_env():
    """The R environment (minor version, architecture, package versions) of the Rscript on PATH,
    as sf_r_env() in sf_parity.R reports it."""
    import json
    import subprocess
    here = os.path.dirname(os.path.abspath(__file__)).replace("\\", "/")
    code = f'source("{here}/sf_parity.R"); cat(jsonlite::toJSON(sf_r_env(), auto_unbox = TRUE))'
    return json.loads(subprocess.run(["Rscript", "-e", code], check=True, capture_output=True, text=True).stdout)


def write_env(env_file=ENV_FILE):
    """Record both languages' build environment; refuse when the fixtures already on disk were built
    under a different one (a mixed build), unless SF_PARITY_NEW_ENV=1 (then rebuild every fixture:
    once env.json is rewritten, nothing detects one left under the old versions)."""
    import json
    env = dict(current_env(), r=r_env())
    if os.path.exists(env_file):
        with open(env_file) as f:
            old = json.load(f)
        if old != env and os.environ.get("SF_PARITY_NEW_ENV") != "1":
            raise SystemExit(f"fixtures/env.json records {old}, but this build runs under {env}. Rebuild every "
                             "fixture under one environment (parity/tools/requirements-parity.txt); set "
                             "SF_PARITY_NEW_ENV=1 when deliberately moving all of them to new versions.")
    os.makedirs(os.path.dirname(os.path.abspath(env_file)), exist_ok=True)
    with open(env_file, "w") as f:
        json.dump(env, f, indent=1, sort_keys=True)
        f.write("\n")


def env_skip_reason(env_file=ENV_FILE):
    """None when the Python fixture tests should run here; otherwise why they are skipped."""
    import json
    if os.environ.get("SF_PARITY_STRICT") == "1":
        return None
    if not os.path.exists(env_file):
        return "parity fixtures record no build environment (fixtures/env.json)"
    with open(env_file) as f:
        want = {k: v for k, v in json.load(f).items() if k != "r"}
    have = current_env()
    diff = {k: (want.get(k), have.get(k)) for k in set(want) | set(have) if want.get(k) != have.get(k)}
    if diff:
        return ("parity fixtures were built under another environment: " +
                ", ".join(f"{k} {w} (here {h})" for k, (w, h) in sorted(diff.items())) +
                "; install parity/tools/requirements-parity.txt on that architecture, or set SF_PARITY_STRICT=1")
    return None


# ------------------------------------------------------------------------------------ fixture files
def write_json_lines(path, obj, line_keys, sort_keys=False):
    """Write a fixture as plain JSON with each element of the `line_keys` entries (a list, or a
    mapping written in key order) on a line of its own: a rebuild that changes a few cases then
    changes a few lines, which git stores as a small delta (a gzip file would be stored whole)."""
    import json

    def dumps(v):
        return json.dumps(v, sort_keys=sort_keys, separators=(",", ":"), allow_nan=False)
    parts = []
    for k, v in obj.items():
        if k in line_keys and isinstance(v, dict):
            body = ",\n".join(dumps(kk) + ":" + dumps(v[kk]) for kk in sorted(v))
            parts.append(dumps(k) + ":{\n" + body + "\n}")
        elif k in line_keys:
            parts.append(dumps(k) + ":[\n" + ",\n".join(dumps(x) for x in v) + "\n]")
        else:
            parts.append(dumps(k) + ":" + dumps(v))
    with open(path, "w", encoding="utf-8", newline="\n") as f:
        f.write("{" + ",\n".join(parts) + "}\n")
