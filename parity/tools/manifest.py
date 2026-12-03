"""Write or verify parity/MANIFEST.md5, the checksum list of every file in the parity folder.

The parity folder must be byte-identical in the Python and R repositories. Each repository's
parity test verifies this manifest, so editing a parity file without regenerating the manifest (and
copying the folder to the other repository) fails both test suites.

Usage: python parity/tools/manifest.py write|verify
"""
import hashlib
import os
import sys

ROOT = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
MANIFEST = os.path.join(ROOT, "MANIFEST.md5")


def included(rel):
    """The one rule both repositories apply (the R test test-parity-panels.R mirrors it): skip any
    path component that starts with "." (dotfiles, macOS "._" files) or is "__pycache__", and the
    locally regenerated fixtures/large/ folder."""
    parts = rel.split("/")
    if any(p.startswith(".") or p == "__pycache__" for p in parts):
        return False
    return not rel.startswith("fixtures/large/") and rel != "MANIFEST.md5"


def entries():
    out = []
    for d, dirs, files in os.walk(ROOT):
        for f in files:
            rel = os.path.relpath(os.path.join(d, f), ROOT).replace(os.sep, "/")
            if included(rel):
                out.append((rel, hashlib.md5(open(os.path.join(d, f), "rb").read()).hexdigest()))
    return sorted(out, key=lambda e: e[0].encode("utf-8"))   # byte order, as R's sort(method = "radix")


def main(mode):
    current = entries()
    text = "".join(f"{h}  {rel}\n" for rel, h in current)
    if mode == "write":
        open(MANIFEST, "w", newline="\n").write(text)
        print(f"wrote {len(current)} entries to {MANIFEST}")
        return 0
    recorded = {}
    if os.path.exists(MANIFEST):
        for line in open(MANIFEST, encoding="utf-8").read().splitlines():
            h, _, rel = line.partition("  ")
            recorded[rel] = h
    now = dict((rel, h) for rel, h in current)
    if recorded != now:
        print("parity/ does not match parity/MANIFEST.md5:")
        for rel in sorted(set(recorded) | set(now)):
            if rel not in now:
                print(f"  missing:   {rel}")
            elif rel not in recorded:
                print(f"  unlisted:  {rel}")
            elif recorded[rel] != now[rel]:
                print(f"  changed:   {rel}")
        print("In the Python repository, after an intended edit: python parity/tools/manifest.py write, then\n"
              "sync.py to the R repositories. In an R repository: re-sync from the Python repository (never edit\n"
              "parity/ here). A changed file you did not edit is corruption (e.g. line-ending conversion).")
        return 1
    print(f"manifest OK ({len(current)} files)")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1] if len(sys.argv) > 1 else "verify"))
