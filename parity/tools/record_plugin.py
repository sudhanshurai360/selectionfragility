"""pytest plugin: record every public-function call the Python test suite makes directly (not calls
the package makes internally), with arguments by parameter name in the encoding of ENCODING.md.
Names are mapped to the shared (R) names: LossPanel.from_losses -> loss_panel, LossPanel.load ->
load_loss_panel, LossPanel.save -> save_loss_panel, LossPanel.from_forecasts -> loss_panel_from_forecasts.

Fidelity check: each new call is replayed in Python before it is kept -- encode, write JSON, read
it back, decode, call -- and compared with a direct call on the test's original arguments (status,
error text, value, warnings). Calls whose replay differs, and calls with Python-only inputs, are not
kept; both are counted by reason. So every recorded case reproduces its source test in Python.

Usage (from the Python repo root):
  SF_RECORD_OUT=.parity_work/calls_Py.json PYTHONPATH=src:parity/tools python -m pytest -p record_plugin
(the parity tests themselves are skipped automatically)
"""
import collections
import copy
import functools
import hashlib
import importlib
import inspect
import json
import os
import sys
import tempfile
import threading

OUT = os.environ["SF_RECORD_OUT"]
_state = {"src": ""}
_local = threading.local()          # per thread: a concurrency test's calls are each recorded
_calls, _keys = [], set()
_dropped = collections.Counter()


def _pkg_depth():
    d, f = 0, sys._getframe(2)
    while f is not None:
        if f.f_globals.get("__name__", "").startswith("selection_fragility"):
            d += 1
        f = f.f_back
    return d


def _record(name, func, args, kwargs, bound_self=None):
    import sf_cases
    sig = inspect.signature(func)
    ba = sig.bind(bound_self, *args, **kwargs) if bound_self is not None else sig.bind(*args, **kwargs)
    named = dict(ba.arguments)
    if bound_self is not None:
        named = {"panel": named.pop(next(iter(named))), **named}
    for k, v in list(named.items()):
        p = sig.parameters.get(k)
        if p is not None and p.kind == p.VAR_KEYWORD:
            named.pop(k)
            named.update(v)
    try:
        enc_args = {k: sf_cases.enc(v) for k, v in named.items() if k not in ("path",) or name not in ("load_loss_panel", "save_loss_panel")}
    except sf_cases.LangOnly as e:
        _dropped[f"Python-only input: {e}"] += 1
        return
    direct_args = dict(named)
    with tempfile.TemporaryDirectory() as tmp:
        if name == "load_loss_panel":
            path = named.get("path")
            if not (isinstance(path, (str, os.PathLike)) and os.path.isfile(path)):
                _dropped["load_loss_panel: path not a readable file"] += 1
                return
            with open(path, encoding="utf-8", newline="") as f:   # the exact text, line endings included
                enc_args["path"] = {"$file_content": f.read()}
            # The direct call reads the same temporary file the replay will, so messages that quote
            # the path agree.
            direct_args["path"] = os.path.join(tmp, "panel.json")
            with open(direct_args["path"], "w", encoding="utf-8", newline="") as f:
                f.write(enc_args["path"]["$file_content"])
        if name == "save_loss_panel":
            enc_args["path"] = {"$tmp_path": True}
            direct_args["path"] = os.path.join(tmp, "saved_panel.json")
        case = {"fn": name, "args": enc_args}
        text = json.dumps(case)
        key = hashlib.sha1(text.encode()).hexdigest()
        if key in _keys:
            return
        # Fidelity check: the decoded replay must reproduce a direct call on the original arguments.
        direct = sf_cases.as_stored(sf_cases.run_values(name, copy.deepcopy(direct_args)))
        replay = sf_cases.as_stored(sf_cases.run_case(json.loads(text)))
        verdict = sf_cases.classify(case, direct, replay)
        if verdict["failures"]:
            _dropped[f"fidelity ({name}): {verdict['failures'][0][0]}"] += 1
            return
    _keys.add(key)
    # The outcome's status and error text let build_cases.py keep every distinct error path.
    _calls.append({"src": _state["src"], **case,
                   "outcome": {"status": direct["status"], "error": direct.get("error", ""), "warnings": direct["warnings"]}})


def _guarded(name, func, args, kwargs, bound_self=None):
    if getattr(_local, "busy", False) or _pkg_depth() != 0:
        return
    _local.busy = True
    try:
        _record(name, func, args, kwargs, bound_self)
    except Exception as e:  # a recorder failure is counted, never raised into the test
        _dropped[f"recorder error: {type(e).__name__}"] += 1
    finally:
        _local.busy = False


def _wrap(name, func):
    @functools.wraps(func)
    def wrapper(*args, **kwargs):
        _guarded(name, func, args, kwargs)
        return func(*args, **kwargs)
    return wrapper


def pytest_ignore_collect(collection_path, config):
    """Never collect the parity tests themselves: they only replay the fixtures being regenerated."""
    if collection_path.name.startswith("test_parity_"):
        return True
    return None


def pytest_configure(config):
    # Property-based tests draw fixed examples (no randomness, no saved-example database), so the
    # same test suite always records the same calls.
    try:
        from hypothesis import settings
        settings.register_profile("sf_record", derandomize=True, database=None)
        settings.load_profile("sf_record")
    except ImportError:
        pass
    s = importlib.import_module("selection_fragility")
    LossPanel = importlib.import_module("selection_fragility.panel").LossPanel
    mods = [m for n, m in list(sys.modules.items()) if n.startswith("selection_fragility")]
    for name in s.__all__:
        f = getattr(s, name)
        if not inspect.isfunction(f):
            continue
        w = _wrap(name, f)
        for m in mods:
            if getattr(m, name, None) is f:
                setattr(m, name, w)
    for meth, shared in (("from_losses", "loss_panel"), ("load", "load_loss_panel"),
                         ("from_forecasts", "loss_panel_from_forecasts")):
        orig = getattr(LossPanel, meth).__func__

        def make(orig=orig, shared=shared):
            @classmethod
            def cm(cls, *args, **kwargs):
                _guarded(shared, orig.__get__(cls, cls), args, kwargs)
                return orig(cls, *args, **kwargs)
            return cm
        setattr(LossPanel, meth, make())
    orig_save = LossPanel.save

    def save(self, *args, **kwargs):
        _guarded("save_loss_panel", orig_save, args, kwargs, bound_self=self)
        return orig_save(self, *args, **kwargs)
    LossPanel.save = save


def pytest_runtest_setup(item):
    _state["src"] = "Py:" + os.path.basename(str(item.fspath)).removeprefix("test_").removesuffix(".py")


def pytest_sessionfinish(session, exitstatus):
    os.makedirs(os.path.dirname(os.path.abspath(OUT)), exist_ok=True)
    json.dump({"format": 2, "calls": _calls, "dropped": dict(_dropped)}, open(OUT, "w"))
    print(f"\nPython recorded {len(_calls)} calls; not kept: {sum(_dropped.values())}")
    for reason, n in _dropped.most_common(15):
        print(f"  {n:6d}  {reason}")
