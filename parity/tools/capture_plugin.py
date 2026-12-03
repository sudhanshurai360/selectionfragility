"""pytest plugin: record every (losses, weights) pair the Python package accepts during its test
suite. Hooks _validate_losses (called by every (L, w) function) in every module that imported it,
recording only after the original returns without error. Writes $SF_CAPTURE_OUT at session end.

Usage (from the Python repo root):
  SF_CAPTURE_OUT=.parity_work/captured_Py.json PYTHONPATH=src:parity/tools python -m pytest -p capture_plugin
(the parity tests themselves are skipped automatically)"""
import hashlib, json, os, sys
import numpy as np
import pytest

OUT = os.environ["SF_CAPTURE_OUT"]
_rows, _keys, _cur = [], set(), {"src": ""}


def _record(L, w):
    try:
        if hasattr(L, "losses"):
            L = L.losses
        if not isinstance(L, dict) or len(L) < 2:
            return
        names = [str(k) for k in L]
        vals = [np.asarray(L[k], float).ravel().tolist() for k in L]
        T = len(vals[0])
        if T * len(vals) > 60000:
            return
        wv = [1.0] * T if w is None else np.asarray(w, float).ravel().tolist()
        key = hashlib.sha1(json.dumps([names, vals, wv]).encode()).hexdigest()
        if key in _keys:
            return
        _keys.add(key)
        _rows.append({"src": _cur["src"], "models": names, "losses": dict(zip(names, vals)), "weights": wv})
    except Exception:
        pass


def pytest_ignore_collect(collection_path, config):
    """Never collect the parity tests themselves: they only replay the fixtures being regenerated."""
    if collection_path.name.startswith("test_parity_"):
        return True
    return None


def pytest_configure(config):
    # Property-based tests draw fixed examples (no randomness, no saved-example database), so the
    # same test suite always captures the same panels (as record_plugin does for calls).
    try:
        from hypothesis import settings
        settings.register_profile("sf_capture", derandomize=True, database=None)
        settings.load_profile("sf_capture")
    except ImportError:
        pass
    import importlib
    frag = importlib.import_module("selection_fragility.fragility")
    orig = frag._validate_losses

    def hooked(L, w=None):
        T = orig(L, w)
        # Record only top-level calls: exactly one package frame (the public function a test
        # called) between this hook and the test. Deeper calls are internal (e.g. bootstrap resamples).
        depth, f = 0, sys._getframe(1)
        while f is not None:
            if f.f_globals.get("__name__", "").startswith("selection_fragility"):
                depth += 1
            f = f.f_back
        if depth == 1:
            _record(L, w)
        return T
    for mod in list(sys.modules.values()):
        if getattr(mod, "__name__", "").startswith("selection_fragility") and getattr(mod, "_validate_losses", None) is orig:
            mod._validate_losses = hooked


def pytest_runtest_setup(item):
    _cur["src"] = "Py:" + os.path.basename(str(item.fspath)).removeprefix("test_").removesuffix(".py")


def pytest_sessionfinish(session, exitstatus):
    os.makedirs(os.path.dirname(os.path.abspath(OUT)), exist_ok=True)
    json.dump(_rows, open(OUT, "w"))
    print(f"\nPython unique panels captured: {len(_rows)}")
