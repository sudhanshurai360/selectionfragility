"""Copy this repository's parity/ folder into the R repositories and verify the copies.

The Python repository's parity/ is the source of truth (edit it there). This regenerates
MANIFEST.md5, mirrors the folder into each target repository -- removing files that no longer exist
here, copying fixtures/large/ too when present -- and then compares every copied file's contents
with the source. With several targets, the R parity test files (tests/testthat/test-parity-*.R,
whose source is the first target, the public R repository) are also copied into the others.

Usage (from the Python repo root):
  python parity/tools/sync.py <public R repo> [<R mirror repo> ...]
"""
import filecmp
import glob
import os
import shutil
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SRC = os.path.normpath(os.path.join(HERE, ".."))


def _same_tree(a, b):
    """True when both trees hold the same files with the same contents (not just sizes and times)."""
    cmp = filecmp.dircmp(a, b, ignore=["__pycache__", ".DS_Store"])
    if cmp.left_only or cmp.right_only or cmp.funny_files:
        return False
    _match, mismatch, errors = filecmp.cmpfiles(a, b, cmp.common_files, shallow=False)
    if mismatch or errors:
        return False
    return all(_same_tree(os.path.join(a, d), os.path.join(b, d)) for d in cmp.common_dirs)


def _check_source():
    # Running a copy of this script from an R repository would make that repository the source and
    # overwrite the real source; refuse unless this parity/ sits in the Python package repository.
    if not os.path.isdir(os.path.join(SRC, "..", "src", "selection_fragility")):
        sys.exit(f"{SRC} is not the Python repository's parity/ folder; run sync.py from the Python repo")


def main(targets):
    if not targets:
        sys.exit(__doc__)
    _check_source()
    for t in targets:
        if not os.path.isdir(os.path.join(t, ".git")):
            sys.exit(f"{t} is not a git repository")
        if os.path.realpath(t) == os.path.realpath(os.path.join(SRC, "..")):
            sys.exit(f"{t} is the source repository itself; nothing to sync")
        dest = os.path.join(t, "parity")
        if os.path.exists(dest) and os.path.samefile(dest, SRC):
            sys.exit(f"{dest} is the source folder itself; refusing to delete it")
        if not os.path.isfile(os.path.join(t, "DESCRIPTION")):
            sys.exit(f"{t} has no DESCRIPTION file; is it the R package repository?")
        with open(os.path.join(t, "DESCRIPTION")) as f:
            if not any(line.strip() == "Package: selectionfragility" for line in f):
                sys.exit(f"{t} is not the selectionfragility package (DESCRIPTION has no 'Package: selectionfragility')")
    # The first target is the source of the R parity test files, which are copied over the others;
    # refuse unless it is the public R repository (the one with the parity workflow) and holds them.
    if not os.path.isfile(os.path.join(targets[0], ".github", "workflows", "parity.yaml")):
        sys.exit(f"{targets[0]} has no .github/workflows/parity.yaml; the first target must be the public R repository")
    if not glob.glob(os.path.join(targets[0], "tests", "testthat", "test-parity-*.R")):
        sys.exit(f"{targets[0]} has no tests/testthat/test-parity-*.R; refusing to sync R parity tests from it")
    for t in targets[1:]:
        if os.path.isfile(os.path.join(t, ".github", "workflows", "parity.yaml")):
            sys.exit(f"{t} also looks like the public R repository; list the public repository first, then mirrors")
    subprocess.run([sys.executable, os.path.join(HERE, "manifest.py"), "write"], check=True)
    for t in targets:
        dest = os.path.join(t, "parity")
        if os.path.exists(dest):
            shutil.rmtree(dest)
        shutil.copytree(SRC, dest, ignore=shutil.ignore_patterns("__pycache__", ".DS_Store"))
        if not _same_tree(SRC, dest):
            sys.exit(f"copy into {dest} does not match the source")
        print(f"synced and verified: {dest}")
    tests = sorted(glob.glob(os.path.join(targets[0], "tests", "testthat", "test-parity-*.R")))
    for t in targets[1:]:
        tdir = os.path.join(t, "tests", "testthat")
        for old in glob.glob(os.path.join(tdir, "test-parity-*.R")):
            if os.path.basename(old) not in {os.path.basename(f) for f in tests}:
                os.remove(old)
        for f in tests:
            shutil.copyfile(f, os.path.join(tdir, os.path.basename(f)))
            if not filecmp.cmp(f, os.path.join(tdir, os.path.basename(f)), shallow=False):
                sys.exit(f"copy of {os.path.basename(f)} into {t} does not match")
        print(f"R parity tests copied from {targets[0]} into {t}: {len(tests)} files")


if __name__ == "__main__":
    main(sys.argv[1:])
