"""Compare R and Python outcomes for every shared case, using the same rules as the test suites
(sf_cases.classify), and summarise where they differ.

Usage: python parity/tools/diff_cases.py <cases.json.gz> <R outcomes.json> <Py outcomes.json> [report.json]

Each differing case is listed under its first failing component -- decode_error, status, error_text,
value, warnings -- with its full failure key. Like the tests, this compares Python against R's
outcome as the reference. Nothing is masked, so bootstrap-dependent differences (resolved by step 4,
shared random numbers) appear here too.
"""
import collections, gzip, json, os, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import sf_cases  # noqa: E402

ORDER = ["decode_error", "status", "error_text", "value", "warnings"]


def main(cases_path, r_path, p_path, report=None):
    cases = json.load(gzip.open(cases_path, "rt"))["cases"]
    R, P = json.load(open(r_path)), json.load(open(p_path))
    assert len(cases) == len(R) == len(P)
    res = collections.defaultdict(list)
    for c, r, p in zip(cases, R, P):
        ref = {k: v for k, v in r.items() if k != "seconds"}
        if ref.get("status") == "ok":
            ref["value"] = sf_cases.na_to_none(ref["value"])
        v = sf_cases.classify(c, ref, p)
        comps = [f[0] for f in v["failures"]]
        cat = next((k for k in ORDER if k in comps), "match")
        res[cat].append({"id": c.get("id"), "fn": c["fn"], "src": c["src"], "key": v["fingerprint"]})
    print(f"shared cases: {len(cases)}")
    for cat in ["match"] + ORDER:
        print(f"  {cat:<15} {len(res[cat]):6d}")
    for cat in ORDER:
        if not res[cat]:
            continue
        by_fn = collections.Counter(x["fn"] for x in res[cat])
        print(f"\n== {cat}: {len(res[cat])} cases; by function: {dict(by_fn.most_common())}")
        shown = set()
        for x in res[cat]:
            if x["fn"] not in shown:
                shown.add(x["fn"])
                print(f"   {x['id']} {x['fn']} ({x['src']}): {x['key'][:300]}")
    if report:
        json.dump(res, open(report, "w"), indent=1)


if __name__ == "__main__":
    main(*sys.argv[1:5])
