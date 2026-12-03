"""Merge the calls recorded from both test suites, plus the hand-written extra calls, into one shared
case list.

Usage: python parity/tools/build_cases.py <calls_R.json> <calls_Py.json> <out cases.json.gz> [<extra_calls.json>]

Keeps every R-recorded call. From Python, a few simulation tests repeat one function thousands of
times, so per (test file, function) it keeps: the first call of every distinct outcome (each
distinct error message and each distinct set of warnings), then evenly spaced calls up to CAP in
total, and always at least one plain success. Error paths are rare among thousands of happy-path calls, so they are never sampled away.
The extra calls (tools/inputs/extra_calls.json, from make_extra_calls.py) reach code paths no test
call does. Identical calls recorded more than once are kept once (the source lists all)."""
import collections, gzip, hashlib, json, os, sys

CAP = 40


def _outcome_key(c):
    o = c.get("outcome") or {}
    return (o.get("status"), o.get("error", ""), tuple(sorted(o.get("warnings") or [])))


def _sample(cs):
    if len(cs) <= CAP:
        return cs
    keep, seen = set(), set()
    for i, c in enumerate(cs):
        k = _outcome_key(c)
        if k != ("ok", "", ()) and k not in seen:
            seen.add(k)
            keep.add(i)
    room = max(CAP - len(keep), 0)
    if room:
        step = len(cs) / room
        keep |= {int(j * step) for j in range(room)}
    ok = [i for i, c in enumerate(cs) if _outcome_key(c) == ("ok", "", ())]
    if ok and not any(i in keep for i in ok):
        keep.add(ok[0])     # no plain success was picked (e.g. CAP or more error outcomes): keep one
    return [cs[i] for i in sorted(keep)]


def main(r_path, py_path, out, extra_path=None):
    def calls(path):
        data = json.load(open(path))
        return data["calls"] if isinstance(data, dict) else data      # format 2 recorders: {calls, dropped}
    r_calls, py_calls = calls(r_path), calls(py_path)
    extra = calls(extra_path) if extra_path else []
    groups = collections.defaultdict(list)
    for c in py_calls:
        groups[(c["src"], c["fn"])].append(c)
    py_kept = [c for cs in groups.values() for c in _sample(cs)]
    cases, index = [], {}
    for c in r_calls + py_kept + extra:
        src = c["src"][0] if isinstance(c["src"], list) else c["src"]
        key = hashlib.sha1(json.dumps({"fn": c["fn"], "args": c["args"]}, sort_keys=True).encode()).hexdigest()
        if key in index:
            if src not in cases[index[key]]["src"]:
                cases[index[key]]["src"].append(src)
            continue
        index[key] = len(cases)
        cases.append({"id": f"c{len(cases):05d}", "src": [src], "fn": c["fn"], "args": c["args"]})
    os.makedirs(os.path.dirname(os.path.abspath(out)), exist_ok=True)
    with gzip.GzipFile(out, "wb", mtime=0) as f:
        # Keys keep the recorded order: argument and model order are part of the call.
        f.write(json.dumps({"format": 1, "cases": cases}, separators=(",", ":"), allow_nan=False).encode())
    print(f"{len(cases)} shared cases ({len(r_calls)} R-recorded, {len(py_kept)} Python-recorded after capping "
          f"{len(py_calls)}, {len(extra)} extra); written to {out}")


if __name__ == "__main__":
    main(*sys.argv[1:5])
