"""Explicit acceptance of moved panel outputs (parity/PARITY.md 8.7.7 step 4g).

Diffs a freshly built parity/fixtures/panels.json against the one committed at git HEAD, field by field,
and classifies every change against the sanctioned 8.7.7(g) / 8.3 move rules. Exits non-zero if ANY
changed field is not explained by a rule -- the guard against a number silently drifting in a rebuild.

Usage (from the Python repo root):
  python parity/tools/diff_panels.py [<new panels.json>] [<old panels.json>]
Defaults: new = parity/fixtures/panels.json (the working tree); old = git HEAD's version of it.

The sanctioned moves (confirmed by the step-3 moved-target audit, 2026-11-23):
  (a) former pending fields now exact   -- a path the OLD panel listed under its "pending" key.
  (b) tiny-weight panels now resolve    -- panels whose max|weight| < 1e-100 (the 1e-100 refusal is gone,
      H2 scales them to [1,2)); any field may move, incl. error->value and null->value (concentration).
  (c) 1e-310 k* cascade                 -- (b) also covers these; the k*/removed/degenerate fields move.
  (d) exact-variance (S18) move         -- mde / significance_boundary / edge.observed_edge changing by a
      small relative amount on any panel (np.var was replaced by the exact two-pass variance).
Anything else is UNEXPLAINED and fails the gate.
"""
import hashlib
import json
import math
import os
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import sf_parity  # noqa: E402

# Recalibrated 2026-11-25 (expert memo): the old flat `0.0 < max|w| < 1e-100 -> accept ANY field` both
# MISSED legitimate moves (concentration_share scale-recovery at max|w| up to 1e-60; the near-zero
# exact-variance collapse) and OVER-sanctioned (it blanket-accepted ANY field -- incl. a k* num->num
# drift -- on a tiny-weight panel, a real masking hole). The rules below are per-(field, direction,
# weight): error->value and null->value moves cannot overwrite a correct prior number, so they are safe
# to sanction; the one num->num surface (the k* cascade) is gated to deep-subnormal weights AND is
# independently brute-force-validated for every T<=12 panel at build time (PARITY.md 6).
TINY_WEIGHT      = 1e-100       # H2 _effective_n refusal boundary (strict <); an error->value lift
CONC_WEIGHT      = 1e-12        # == pivot.py _DEGENERATE_FLOOR; raw-weight denom underflow -> null
SUBNORMAL_WEIGHT = 2.225e-308   # smallest normal double; products below are subnormal (k* cascade regime)
D_PATHS = {"mde", "significance_boundary", "edge.observed_edge"}
D_REL = 0.02   # the S18 variance move is ~0.35%; bound a gross relative change so it still fails
D_ABS = 1e-14  # S18/B5 absolute tolerance: a noise->exact-0 collapse (infinite relative change) is sanctioned
EFF_N_FIELDS = {"edge", "mde", "significance_boundary", "mcb_bound"}   # fields through H2 _effective_n
KSTAR_PREFIXES = ("decision_breakdown", "breakdown_vs_rivals", "fragility_deterministic")


def _content_key(p):
    """A STABLE key from the panel's INPUT (src + losses + weights + models). Panel `id`s (`p{n:04d}`,
    build_fixtures.py) are POSITIONAL -- assigned by enumeration order after dedup -- so they shift
    whenever the panel set changes (a new test adds/removes panels), and matching old vs new by id
    then compares unrelated panels. Matching by input content diffs each panel against the baseline
    panel that tests the SAME thing, and lets added/removed panels fall out as a set change (no drift
    to check) rather than masquerading as huge 'moves'.

    `models` is part of the key: it feeds the computation (sf_parity keys losses by model name and
    tie-breaks via sorted(L), so the pooled/condorcet winner labels depend on it), so two panels that
    differ ONLY in their model names/order can legitimately produce different `expected`. Omitting it
    collapsed such pairs onto one key (the dict comp below keeps the last), silently dropping one panel
    from the diff -- a hole in the drift gate. With `models` in the key every fixture panel is unique."""
    return hashlib.sha1(
        json.dumps([p.get("src"), p.get("losses"), p.get("weights"), p.get("models")], sort_keys=True).encode("utf-8")
    ).hexdigest()


def _by_key(doc):
    return {_content_key(p): p for p in doc["panels"]}


def _load_committed(path):
    rel = os.path.relpath(path, os.path.join(HERE, "..", ".."))
    blob = subprocess.run(["git", "show", f"HEAD:{rel}"], cwd=os.path.join(HERE, "..", ".."),
                          capture_output=True, text=True, check=True).stdout
    return json.loads(blob)


def classify(panel_new, panel_old, path, kind, old_val, new_val):
    pending = panel_old.get("pending", {})
    if any(path == k or path.startswith(k + c) for k in pending for c in ("_", ".", "[")):
        return "a: former pending field now exact"
    w = panel_new.get("weights", [])
    mx = max((abs(float(x)) for x in w), default=0.0)
    base = path.split("[")[0]
    # c1: H2 effective-n refusal lifted on a tiny-weight panel -- error->value ONLY (no prior number to
    # overwrite, so inherently safe to sanction).
    if (0.0 < mx < TINY_WEIGHT and kind == "error-vs-value" and base in EFF_N_FIELDS
            and isinstance(old_val, dict) and sf_parity.ERROR_KEY in old_val):
        return "c1: H2 effective-n refusal lifted (error->value)"
    # c3: concentration_share scale recovery -- the old raw-weight denominator underflowed the 1e-12
    # floor and returned null; the scaled-weight (B7) recomputation resolves it. null->value ONLY.
    # Direction LOCKED to old_val is None (2026-11-25, L7): without it a reverse value->null regression
    # would be mis-sanctioned. (Cannot mask a wrong NUMBER -- num->num emits kind 'number' -- but a
    # value->null silent output change is exactly what the gate must still catch.)
    if (base == "concentration_share" and kind == "null-vs-value" and 0.0 < mx < CONC_WEIGHT
            and old_val is None):
        return "c3: concentration_share scale recovery (null->value)"
    # c2: subnormal-product k* cascade -- the ONLY num->num surface; gated to deep-subnormal weights, to
    # kind=="number" (2026-11-25, L7: without the kind gate a value->error/null/shape regression on a k*
    # path at a subnormal weight would be mis-sanctioned -- c1/c3 gate kind+direction, c2 must too), AND
    # independently brute-force-validated for every T<=12 panel at build time (PARITY.md 6).
    if (0.0 < mx < SUBNORMAL_WEIGHT and kind == "number"
            and any(path.startswith(p) for p in KSTAR_PREFIXES)):
        return "c2: subnormal-product k* cascade (brute-forced)"
    # d: exact-variance (S18) move -- a small RELATIVE change, or a near-zero ABSOLUTE collapse to 0.
    if base in D_PATHS and kind == "number" and isinstance(old_val, (int, float)) and isinstance(new_val, (int, float)):
        o, n = float(old_val), float(new_val)
        if math.isfinite(o) and math.isfinite(n) and (abs(o - n) <= D_REL * max(abs(o), abs(n)) or abs(o - n) <= D_ABS):
            return "d: exact-variance (S18) move"
    return None


def main(new_path=None, old_path=None):
    new_path = new_path or os.path.join(HERE, "..", "fixtures", "panels.json")
    old = _load_committed(old_path or new_path)
    with open(new_path, encoding="utf-8") as f:
        new = json.load(f)
    old_by, new_by = _by_key(old), _by_key(new)
    if set(old_by) != set(new_by):
        only_old = sorted(old_by[k]["id"] for k in set(old_by) - set(new_by))
        only_new = sorted(new_by[k]["id"] for k in set(new_by) - set(old_by))
        print(f"PANEL SET CHANGED (matched by input content): {len(only_old)} baseline panel(s) have no "
              f"counterpart in the new set, {len(only_new)} new panel(s) have none in the baseline -- a "
              f"changed test set, no drift to check for these. first removed {only_old[:3]}, "
              f"first added {only_new[:3]}")
    accepted, unexplained = {}, []
    for key in sorted(set(old_by) & set(new_by)):
        po, pn = old_by[key], new_by[key]
        pid = pn["id"]   # readable id for reporting (inputs match, so old/new describe the same panel)
        for path, kind, e, a in sf_parity.compare(po["expected"], pn["expected"]):
            rule = classify(pn, po, path, kind, e, a)
            if rule:
                accepted.setdefault(rule, []).append((pid, path))
            else:
                unexplained.append((pid, path, kind, e, a))
    print(f"\n{sum(len(v) for v in accepted.values())} changed field(s) across "
          f"{len(set(p for v in accepted.values() for p, _ in v))} panel(s), all sanctioned:")
    for rule in sorted(accepted):
        ex = accepted[rule][:4]
        print(f"  [{rule}] {len(accepted[rule])} field(s), e.g. {[f'{p}:{path}' for p, path in ex]}")
    if unexplained:
        print(f"\nUNEXPLAINED ({len(unexplained)}) -- gate FAILS:")
        for pid, path, kind, e, a in unexplained[:20]:
            print(f"  {pid}: {path} [{kind}] {e!r} -> {a!r}")
        return 1
    print("\nAll panel moves are sanctioned (8.7.7(g)). Acceptance gate PASSED.")
    return 0


if __name__ == "__main__":
    sys.exit(main(*sys.argv[1:3]))
