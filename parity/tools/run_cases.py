"""Replay every shared case in Python and write the outcomes, with progress logging and a per-case
time limit (sf_cases.run_case_limited: a case that exceeds it gets status "timeout"). run_cases.R
has no limit: R refuses most of the sizes that hang Python, except E16's memory case (PARITY.md).

Usage (from the Python repo root):
  PYTHONPATH=src python parity/tools/run_cases.py <cases.json.gz> <out.json> [--reuse-release=<old out.json>]

Next to <out.json> it writes <out.json>.keys: {"out_sha1": SHA-1 of <out.json>'s bytes, "keys": each
outcome's case key (build_case_fixture.case_key)}. --reuse-release copies the outcomes of the
release-tier cases (slow_cases.json; never committed, and most of the replay's time) from an
earlier replay instead of running them again, matched by case key. It refuses an earlier replay
whose .keys is missing, has another length, or does not match that file's bytes (a stale .keys),
and one that lacks an outcome for some release-tier case. The old file is read before anything is
written, so it may be <out.json> itself. Use it only when the change cannot affect those cases (see
PARITY.md section 6); a full replay before a release runs them all."""
import gzip, hashlib, json, os, sys, time

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import sf_cases  # noqa: E402
from build_case_fixture import case_key  # noqa: E402


def load_reuse(path):
    """{case key: outcome} from an earlier replay, checked against its .keys file."""
    if not os.path.exists(path + ".keys"):
        raise SystemExit(f"{path}.keys not found: the earlier replay's outcomes cannot be matched to cases")
    with open(path, "rb") as f:
        raw = f.read()
    with open(path + ".keys") as f:
        meta = json.load(f)
    if not isinstance(meta, dict) or "out_sha1" not in meta or "keys" not in meta:
        raise SystemExit(f"{path}.keys has no checksum (written by an older run_cases.py); replay in full")
    if meta["out_sha1"] != hashlib.sha1(raw).hexdigest():
        raise SystemExit(f"{path}.keys does not belong to {path} (the file changed after its keys were written)")
    outs = json.loads(raw.decode("utf-8"))
    if len(outs) != len(meta["keys"]):
        raise SystemExit(f"{path} and its .keys disagree in length")
    return dict(zip(meta["keys"], outs))


def write_outputs(out, keys, path):
    """Write the outcomes and, after them, the .keys file holding their checksum."""
    os.makedirs(os.path.dirname(os.path.abspath(path)), exist_ok=True)
    raw = json.dumps(out, allow_nan=False).encode("utf-8")
    with open(path, "wb") as f:
        f.write(raw)
    with open(path + ".keys", "w") as f:
        json.dump({"out_sha1": hashlib.sha1(raw).hexdigest(), "keys": keys}, f)


def reused_outcomes(cases, keys, old, release):
    """{position: outcome} for the release-tier cases taken from `old`; stops if one is missing."""
    picked = {i: old.get(k) for i, k in enumerate(keys) if k in release}
    missing = [cases[i]["id"] for i, o in picked.items() if o is None]
    if missing:
        raise SystemExit(f"release-tier cases with no outcome in the earlier replay: {missing[:10]}")
    return picked


def main(argv):
    cases = json.load(gzip.open(argv[1], "rt"))["cases"]
    keys = [case_key(c) for c in cases]
    reuse = [a.split("=", 1)[1] for a in argv[3:] if a.startswith("--reuse-release=")]
    picked = {}
    if reuse:
        with open(os.path.join(HERE, "slow_cases.json")) as f:
            release = set(json.load(f)["release"])
        picked = reused_outcomes(cases, keys, load_reuse(reuse[0]), release)
    t0 = time.time()
    out, slow = [], []
    for i, c in enumerate(cases):
        if i in picked:
            out.append(picked[i])
            continue
        t = time.time()
        res = sf_cases.run_case_limited(c)
        res["seconds"] = round(time.time() - t, 3)
        out.append(res)
        if res["seconds"] > 20:
            slow.append((c["id"], c["fn"], c["src"][0], res["seconds"]))
            print(f"  slow: {c['id']} {c['fn']} ({c['src'][0]}) {res['seconds']:.0f}s [{res['status']}]", flush=True)
        if (i + 1) % 250 == 0:
            print(f"{i + 1}/{len(cases)} cases, {time.time() - t0:.0f}s elapsed", flush=True)
    write_outputs(out, keys, argv[2])
    print(f"Python replayed {len(out) - len(picked)} cases in {time.time() - t0:.0f}s ({len(picked)} release-tier "
          f"outcomes reused); {len(slow)} took over 20s; {sum(r['status'] == 'timeout' for r in out)} timed out",
          flush=True)


if __name__ == "__main__":
    main(sys.argv)
