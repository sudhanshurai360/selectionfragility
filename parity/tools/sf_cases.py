"""Shared call cases, Python side: encode arguments (format 2, see ENCODING.md), decode them, call a
function under its shared (R) name, put the outcome in canonical form, and classify an outcome
against a target. The R twin is sf_cases.R; the two apply identical comparison rules (classify,
keys, decisions). Two Python-only safeguards have no R twin, since the targets are R's outcomes and
the Python side is where the harness meets result shapes it was not written for: HarnessError
(a failure inside canon() is a harness gap, recorded as a decode error) and the A3 stub."""
import datetime
import gzip
import hashlib
import json
import math
import os
import re
import sys
import tempfile
import warnings

import numpy as np

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import sf_parity  # noqa: E402

import selection_fragility as s  # noqa: E402
from selection_fragility.panel import LossPanel  # noqa: E402


class LangOnly(Exception):
    """An input the other language cannot represent (see ENCODING.md, "Language-only inputs")."""


class HarnessError(Exception):
    """The harness itself cannot handle a case (e.g. canon() meets a result shape it was not written
    for). Recorded as a decode_error, never as a package outcome: the build stops on it and the
    test fails, so a harness gap is never pinned as a known failure."""


_SPECIAL_OUT = {"NaN": math.nan, "Inf": math.inf, "-Inf": -math.inf}


# ------------------------------------------------------------------------------------------- encode
def _scalar(v):
    if v is None:
        return {"$na": True}
    if isinstance(v, (bool, np.bool_)):
        return bool(v)
    if isinstance(v, (int, np.integer)):
        return int(v)
    if isinstance(v, (float, np.floating)):
        v = float(v)
        if math.isnan(v):
            return "NaN"
        if math.isinf(v):
            return "Inf" if v > 0 else "-Inf"
        return v
    if isinstance(v, str):
        return v
    raise LangOnly(f"value of type {type(v).__name__}")


def _vtype(vals):
    present = [v for v in vals if v is not None]
    if all(isinstance(v, (bool, np.bool_)) for v in present):
        return "logical"
    if all(isinstance(v, (int, np.integer)) and not isinstance(v, (bool, np.bool_)) for v in present):
        return "integer"
    if all(isinstance(v, (int, float, np.integer, np.floating)) and not isinstance(v, (bool, np.bool_)) for v in present):
        return "double"
    if all(isinstance(v, str) for v in present):
        return "character"
    raise LangOnly("mixed-type sequence")


def _is_time(v):
    import pandas as pd
    return isinstance(v, (datetime.date, pd.Timestamp, np.datetime64))


def _enc_times(vals):
    import pandas as pd
    present = [v for v in vals if v is not None]
    if all(isinstance(v, datetime.date) and not isinstance(v, datetime.datetime) for v in present):
        return {"$dates": [v.isoformat() if v is not None else {"$na": True} for v in vals]}
    ts = [pd.Timestamp(v) if v is not None else None for v in vals]
    tzs = {str(t.tz) if t.tz is not None else None for t in ts if t is not None}
    if len(tzs) > 1:
        raise LangOnly("timestamps in several time zones")
    return {"$datetimes": {"values": [t.strftime("%Y-%m-%dT%H:%M:%S") if t is not None else {"$na": True} for t in ts],
                           "tz": next(iter(tzs)) if tzs else None}}


def enc(x, top=True):
    """Encode one argument value (ENCODING.md). Raises LangOnly for inputs R cannot represent."""
    import pandas as pd
    if x is None:
        return {"$null": True} if top else {"$na": True}
    if isinstance(x, LossPanel):
        return {"$panel": {"losses": enc(dict(x.losses)), "weights": enc(np.asarray(x.weights, float)),
                           "labels": enc(list(x.labels)), "labels_are_positional": bool(x.labels_are_positional)}}
    if isinstance(x, pd.Series):
        raise LangOnly("pandas Series")
    if isinstance(x, pd.DataFrame):
        if any(pd.api.types.is_extension_array_dtype(t) for t in x.dtypes):
            raise LangOnly("pandas extension dtype")
        if not all(isinstance(c, str) for c in x.columns):
            raise LangOnly("non-string column names")
        if not x.index.is_unique:
            raise LangOnly("DataFrame with duplicate index labels (R row names must be unique)")
        default_index = isinstance(x.index, pd.RangeIndex) and x.index.start == 0 and x.index.step == 1
        return {"$frame": {"columns": list(x.columns),
                           "data": [enc(list(x.iloc[:, j]), top=False) for j in range(x.shape[1])],
                           "index": None if default_index else enc(list(x.index), top=False)}}
    if isinstance(x, np.ndarray):
        if x.ndim == 2:
            return {"$matrix": {"nrow": int(x.shape[0]), "ncol": int(x.shape[1]),
                                "columns": [[_scalar(v) for v in x[:, j].tolist()] for j in range(x.shape[1])],
                                "colnames": None}}
        if x.ndim != 1:
            raise LangOnly(f"{x.ndim}-D array")
        x = x.tolist()
    if isinstance(x, (list, tuple)):
        if any(isinstance(v, (list, tuple, dict, np.ndarray, LossPanel, pd.DataFrame)) for v in x):
            return {"$ulist": [enc(v, top=False) for v in x]}
        if x and all(v is None or _is_time(v) for v in x) and any(v is not None for v in x):
            return _enc_times(list(x))
        return {"$vec": {"type": _vtype(list(x)), "values": [_scalar(v) for v in x]}}
    if isinstance(x, dict):
        if not all(isinstance(k, str) for k in x):
            raise LangOnly("dict keys that are not strings")
        return {"$list": [[k, enc(v, top=False)] for k, v in x.items()]}
    if _is_time(x):
        return _enc_times([x])
    return _scalar(x)


# ------------------------------------------------------------------------------------------- decode
def _dscalar(v):
    if isinstance(v, dict) and v == {"$na": True}:
        return None
    if isinstance(v, str):
        return _SPECIAL_OUT.get(v, v)
    return v


def _typed(t, vals):
    out = []
    for v in vals:
        v = None if v == {"$na": True} else (v if t == "character" else _dscalar(v))   # text "NaN" stays text
        if v is None:
            out.append(None)
        elif t == "double":
            out.append(float(v))
        elif t == "integer":
            out.append(int(v))
        elif t == "logical":
            out.append(bool(v))
        elif t == "character":
            out.append(str(v))
        else:
            raise ValueError(f"unknown vector type {t!r}")
    return out


def dec(x, tmp):
    """Decode one encoded argument (ENCODING.md) into a Python value."""
    import pandas as pd
    if isinstance(x, list):
        raise ValueError("bare JSON array in encoded arguments (expected a $-token)")
    if not isinstance(x, dict):
        return _dscalar(x)
    if len(x) != 1 or not next(iter(x)).startswith("$"):
        raise ValueError(f"not an encoding token: {list(x)[:3]}")
    (k, v), = x.items()
    if k == "$null":
        return None
    if k == "$na":
        if v is not True:
            raise ValueError("$na must be true")
        return None
    if k == "$vec":
        return _typed(v["type"], v["values"])
    if k == "$named":
        return dict(zip(v["names"], _typed(v["type"], v["values"])))
    if k == "$list":
        if not isinstance(v, list):
            raise ValueError("$list must hold [name, value] pairs")
        return {name: dec(val, tmp) for name, val in v}
    if k == "$ulist":
        return [dec(e, tmp) for e in v]
    if k == "$dates":
        return [None if isinstance(d, dict) else datetime.date.fromisoformat(d) for d in v]
    if k == "$datetimes":
        return [None if isinstance(t, dict) else
                pd.Timestamp(datetime.datetime.strptime(t, "%Y-%m-%dT%H:%M:%S")).tz_localize(v["tz"]) if v["tz"]
                else pd.Timestamp(datetime.datetime.strptime(t, "%Y-%m-%dT%H:%M:%S"))
                for t in v["values"]]
    if k == "$matrix":
        cols = [np.asarray([np.nan if _dscalar(e) is None else _dscalar(e) for e in c], float) for c in v["columns"]]
        arr = np.column_stack(cols) if cols else np.zeros((v["nrow"], 0))
        return pd.DataFrame(arr, columns=v["colnames"]) if v["colnames"] is not None else arr
    if k == "$frame":
        # A one-row R data frame arrives with scalar columns (and a scalar index); keep them vectors.
        def _vec(x):
            return x if isinstance(x, (list, tuple, np.ndarray, pd.Index, pd.Series)) else [x]
        cols = [_vec(dec(c, tmp)) for c in v["data"]]
        df = pd.DataFrame({i: c for i, c in enumerate(cols)}) if cols else pd.DataFrame()
        df.columns = v["columns"]
        if v["index"] is not None:
            df.index = _vec(dec(v["index"], tmp))
        return df
    if k == "$panel":
        # A T=1 panel from R arrives with scalar losses and weights; atleast_1d keeps them vectors.
        losses = {m: np.atleast_1d(np.asarray([np.nan if e is None else e for e in np.atleast_1d(vals).tolist()], float))
                  for m, vals in dec(v["losses"], tmp).items()}
        labels = dec(v["labels"], tmp)
        return LossPanel(losses, np.atleast_1d(np.asarray(dec(v["weights"], tmp), float)),
                         labels if isinstance(labels, list) else [labels], v["labels_are_positional"], _validated=True)
    if k == "$file_content":
        path = os.path.join(tmp, "panel.json")
        with open(path, "w", encoding="utf-8", newline="") as f:   # the exact text: no newline translation
            f.write(v)
        return path
    if k == "$tmp_path":
        return os.path.join(tmp, "saved_panel.json")
    raise ValueError(f"unknown encoding token {k!r}")


# --------------------------------------------------------------------------------- call + canon
def call(fn, args):
    if fn == "loss_panel":
        return LossPanel.from_losses(**args)
    if fn == "loss_panel_from_forecasts":
        return LossPanel.from_forecasts(**args)
    if fn == "load_loss_panel":
        return LossPanel.load(args["path"])
    if fn == "save_loss_panel":
        return args["panel"].save(args["path"])
    if fn in ("summary", "as.data.frame"):
        # R's S3 methods: the panel is their first argument ("object" / "x"). Python's planned
        # equivalents (PARITY.md A3) are used as soon as they exist, so the cases then show "fixed".
        meth = "summary" if fn == "summary" else "to_frame"
        if not hasattr(LossPanel, meth):
            raise NotImplementedError(f"{fn}() has no Python equivalent yet (PARITY.md A3)")
        rest = dict(args)
        panel = rest.pop("object" if fn == "summary" else "x", None)
        if panel is None:
            panel = rest.pop("panel", None)
        if panel is None:
            raise HarnessError(f"{fn}() case has no panel argument (object, x or panel)")
        return getattr(panel, meth)(**rest)
    return getattr(s, fn)(**args)


def _lab(v):
    if hasattr(v, "strftime"):
        hms = (getattr(v, "hour", 0), getattr(v, "minute", 0), getattr(v, "second", 0))
        return v.strftime("%Y-%m-%d") if hms == (0, 0, 0) else v.strftime("%Y-%m-%d %H:%M:%S")
    if isinstance(v, np.generic):
        return v.item()
    return v


def _positional(fn, v, names):
    """Map a plain tuple result to R's field names by position (Python returns plain tuples until
    PARITY.md A5). Extra elements become "<extra i>" fields, so they show as a difference. A named
    tuple (A5) stops here on purpose: canon must then read its field names, not positions."""
    if hasattr(v, "_fields"):
        raise HarnessError(f"canon({fn}): named result {type(v).__name__} -- A5 has landed; "
                                  "update canon() to read field names")
    vals = list(v)
    out = {name: vals[i] for i, name in enumerate(names) if i < len(vals)}
    out.update({f"<extra {i}>": vals[i] for i in range(len(names), len(vals))})
    return out


_COMPARE_FIELDS = ("previous_champion", "current_champion", "champion_changed", "champion_without_new_periods",
                   "n_new_periods", "old_champion_still_in_mcs", "k_star", "churn_base_rate", "act", "mcs_error")


def _order(d):
    """The names of a mapping in the order the user sees them (printing, iteration). Compared as a
    field of its own, since the value comparison itself ignores the order of names."""
    return list(d)


def _frame_column(col):
    """One data-frame column as R's .sf_canon + sf_as_stored give it: missing cells (None, pd.NA,
    NaT, a categorical's missing value, a NaN in a non-float column) null; a NaN in a float column
    stays NaN (R writes NaN as "NaN" and NA as null, so a float column meaning "missing" must hold
    None or pd.NA, not NaN); a date-time column (or an object column of times)
    formatted as R formats a whole vector -- with the time on every row when any row has a nonzero
    time (fractions of a second count, but are not printed), else the date only."""
    import pandas as pd
    if isinstance(col.dtype, pd.CategoricalDtype):
        col = col.astype(object).where(col.notna(), None)
    present = [x for x in col.tolist() if not (x is None or x is pd.NA or x is pd.NaT
                                              or (isinstance(x, float) and math.isnan(x)))]
    if (not pd.api.types.is_datetime64_any_dtype(col.dtype) and present
            and all(isinstance(x, (pd.Timestamp, datetime.datetime)) for x in present)):
        try:
            col = pd.Series(pd.to_datetime(col.tolist()))      # an object column of times: one vector, as R
        except (ValueError, TypeError):
            pass                                               # e.g. mixed time zones: row by row below
    if pd.api.types.is_datetime64_any_dtype(col.dtype):
        present = col.dropna()
        timed = bool(((present.dt.hour != 0) | (present.dt.minute != 0) | (present.dt.second != 0) |
                      (present.dt.microsecond != 0) | (present.dt.nanosecond != 0)).any())
        fmt = "%Y-%m-%d %H:%M:%S" if timed else "%Y-%m-%d"
        return [None if pd.isna(x) else x.strftime(fmt) for x in col.tolist()]
    floats = pd.api.types.is_float_dtype(col.dtype)
    out = []
    for x in col.tolist():
        if isinstance(x, (float, np.floating)) and (floats or not math.isnan(x)):
            out.append(x)                     # NaN is a value only in a float column; elsewhere it marks a gap
        elif x is None or x is pd.NA or x is pd.NaT or isinstance(x, (float, np.floating)):
            out.append(None)                  # (a float here is a NaN outside a float column)
        else:
            out.append(_lab(x))
    return out


def canon(fn, v):
    """Canonical, language-neutral form of a return value (R twin: .sf_canon). Results read through
    a fixed list of fields also carry every other field, as "<extra name>", so a field one language
    adds shows as a difference instead of being dropped."""
    if isinstance(v, LossPanel):
        return {"models": list(v.losses), "losses": {m: np.asarray(v.losses[m], float).tolist() for m in v.losses},
                "weights": np.asarray(v.weights, float).tolist(), "labels": [_lab(l) for l in v.labels],
                "labels_are_positional": bool(v.labels_are_positional)}
    if fn == "decision_breakdown":
        out = _positional(fn, v, ("k", "binding_opponent", "removed0", "ties"))
        out["k"], out["removed0"] = int(out["k"]), [int(i) for i in out["removed0"]]
        if "ties" in out:
            out["ties"] = list(out["ties"])
        return out
    if fn == "breakdown_number":
        out = _positional(fn, v, ("k", "removed0"))
        out["k"], out["removed0"] = int(out["k"]), [int(i) for i in out["removed0"]]
        return out
    if fn == "per_period_winner" and isinstance(v, tuple):
        out = _positional(fn, v, ("winner", "tied"))
        out["tied"] = list(out["tied"])
        return out
    if fn in ("mcs", "model_confidence_set", "winner_stability", "exchangeable_benchmark"):
        fields = {"mcs": ("surviving0", "p", "elimination"), "model_confidence_set": ("surviving", "p", "elimination"),
                  "winner_stability": ("stability", "freq"), "exchangeable_benchmark": ("median", "p05", "p95")}[fn]
        out = _positional(fn, v, fields)
        if fn == "mcs":
            out["surviving0"] = [int(i) for i in out["surviving0"]]
        if fn == "model_confidence_set":
            out["surviving"] = list(out["surviving"])
        if fn == "winner_stability":
            out["freq"] = dict(out["freq"])
            out["<freq order>"] = _order(out["freq"])
        return out
    if fn == "compare":
        out = {k: getattr(v, k) for k in _COMPARE_FIELDS}
        out.update({f"<extra {k}>": x for k, x in vars(v).items() if k not in _COMPARE_FIELDS and not k.startswith("_")})
        return out
    if fn == "fragility" and isinstance(v, dict):
        out = dict(v, responsible=[_lab(x) for x in v["responsible"]])
        if isinstance(v.get("winner_freq"), dict) and v["winner_freq"]:
            out["<winner_freq order>"] = _order(v["winner_freq"])
        return out
    if fn in ("summary", "as.data.frame") and hasattr(v, "columns"):
        # a data frame (A3): its columns as lists, plus their order, as R's .sf_canon gives them.
        # A missing cell (None, pd.NA, NaT) is null like R's NA; a float NaN stays NaN (R writes NaN
        # as "NaN"); dates and times render as R's do (_lab).
        out = {str(col): _frame_column(v[col]) for col in v.columns}
        out["<columns>"] = [str(col) for col in v.columns]
        return out
    if fn == "surprise_concentration" and isinstance(v, dict):
        return dict(v, hardest=_lab(v["hardest"]))
    return v


def clean(x):
    if isinstance(x, (np.floating, float)):
        x = float(x)
        return "NaN" if math.isnan(x) else ("Inf" if x == math.inf else ("-Inf" if x == -math.inf else x))
    if isinstance(x, np.bool_):
        return bool(x)
    if isinstance(x, np.integer):
        return int(x)
    if isinstance(x, np.ndarray):
        return clean(x.tolist())
    if isinstance(x, dict):
        return {str(k): clean(v) for k, v in x.items()}
    if isinstance(x, (list, tuple)):
        return [clean(v) for v in x]
    if isinstance(x, (str, bool, int)) or x is None:
        return x
    return str(x)


def run_values(fn, args):
    """Call with already-decoded arguments; return the canonical outcome. Warnings are kept in the
    order they were raised, with repeats, so both "printed once" and their order are checkable."""
    with warnings.catch_warnings(record=True) as ws:
        warnings.simplefilter("always")
        out = None
        try:
            result = call(fn, args)
        except HarnessError as e:   # a harness gap, never a package outcome (see HarnessError)
            out = {"status": "decode_error", "error": f"HarnessError: {e}"}
        except Exception as e:  # the error is the outcome
            msg = str(e).strip().strip("'\"") if isinstance(e, KeyError) else str(e)
            out = {"status": "error", "error": msg}
        if out is None:
            try:   # the package returned: any failure from here on is the harness's, not an outcome
                out = {"status": "ok", "value": clean(canon(fn, result))}
            except Exception as e:
                out = {"status": "decode_error", "error": f"HarnessError: canon({fn}): {type(e).__name__}: {e}"}
        out["warnings"] = [str(w.message) for w in ws
                           if not issubclass(w.category, (DeprecationWarning, ResourceWarning))]
    return out


def scrub_tmp(out, tmp):
    """Replace this run's temp directory, exactly as created, by "<dir>" in the error and warnings:
    the file name stays, so a message naming the wrong file still differs."""
    def sub(text):
        for d in sorted({tmp, os.path.realpath(tmp)}, key=len, reverse=True):
            for sep in ("/", "\\"):
                text = text.replace(d + sep, "<dir>/")
        return text
    out = dict(out)
    if "error" in out:
        out["error"] = sub(out["error"])
    out["warnings"] = [sub(w) for w in out.get("warnings", [])]
    return out


def run_case(case):
    with tempfile.TemporaryDirectory() as tmp:
        try:
            args = {k: dec(v, tmp) for k, v in case["args"].items()}
        except Exception as e:  # a decoding failure is a tooling bug, never a package outcome
            return {"status": "decode_error", "error": f"{type(e).__name__}: {e}", "warnings": []}
        return scrub_tmp(run_values(case["fn"], args), tmp)


def as_stored(out):
    """An outcome exactly as the replay tools store it (JSON written and read back). Tests, replay
    and the recorder's fidelity check all compare this form, so they judge the same representation."""
    return json.loads(json.dumps(out, allow_nan=False))


CASE_TIME_LIMIT = 300   # seconds; a case that runs longer is recorded with status "timeout"


class _CaseTimeout(BaseException):   # BaseException, so run_values' `except Exception` cannot swallow it
    pass


def run_case_limited(case, limit=CASE_TIME_LIMIT):
    """run_case with a time limit, so a call that hangs becomes an outcome instead of a stuck run.
    The limit needs SIGALRM (macOS/Linux); elsewhere the case runs without one."""
    import signal
    if not hasattr(signal, "SIGALRM"):
        return run_case(case)

    def _alarm(signum, frame):
        raise _CaseTimeout()
    old = signal.signal(signal.SIGALRM, _alarm)
    signal.alarm(limit)
    try:
        return run_case(case)
    except _CaseTimeout:
        return {"status": "timeout", "error": "exceeded the per-case time limit", "warnings": []}
    finally:
        signal.alarm(0)
        signal.signal(signal.SIGALRM, old)


# ------------------------------------------------------------------------------------ fixture I/O
def resolve_pool(x, pool):
    if isinstance(x, dict):
        if len(x) == 1 and "$pool" in x:
            return pool[x["$pool"]]
        return {k: resolve_pool(v, pool) for k, v in x.items()}
    if isinstance(x, list):
        return [resolve_pool(v, pool) for v in x]
    return x


def load_fixture(path):
    """A case fixture: plain JSON (committed) or gzipped (the large, uncommitted one)."""
    with (gzip.open(path, "rt", encoding="utf-8") if path.endswith(".gz") else open(path, encoding="utf-8")) as f:
        data = json.load(f)
    pool = data.get("pool", {})
    return [dict(c, args=resolve_pool(c["args"], pool), expected=resolve_pool(c["expected"], pool)) for c in data["cases"]]


# ---------------------------------------------------------------------------------- classification
# Nothing is masked: every field, the error status and text, and the warnings (with counts and
# order; compared verbatim, without the literal rules that apply to error text) are compared. A bootstrap-dependent value that differs between the languages until shared random
# numbers land (PARITY.md step 4) is a known failure like any other, pinned by its exact key.

_LITERALS = [
    # Replay temp files: their random directory. The replay tools already replace the exact
    # directory (scrub_tmp); this rule catches a path written in another form.
    (r"[^ \t\n'\"]*[/\\]((?:saved_)?panel\.json)", r"<dir>/\1"),
    (r"\bLossPanel\.from_losses\b", "loss_panel"), (r"\bLossPanel\b", "loss_panel"),
    (r"\bNULL\b", "None"), (r"\bTRUE\b", "True"), (r"\bFALSE\b", "False"),
    (r"\bnan\b", "NaN"), (r"\binf\b", "Inf"),
]
_ASCII_WS = " \t\n\r\f\v"


def scrub_paths(msg):
    """Replace the random directory of a replay temp file in a message (the first literal rule)."""
    pat, rep = _LITERALS[0]
    return re.sub(pat, rep, msg, flags=re.ASCII)


def literal_norm(msg):
    """Equate only the native literals PARITY.md section 1 allows to differ. ASCII-only rules."""
    for pat, rep in _LITERALS:
        msg = re.sub(pat, rep, msg, flags=re.ASCII)
    return re.sub(r"[ \t\n\r\f\v]+", " ", msg).strip(_ASCII_WS)


def contains_phrase(text, phrase):
    """True when `phrase` occurs in `text` as a whole word: where the phrase starts (ends) with a
    letter, digit or underscore, it must not be preceded (followed) by one -- so the parameter T does
    not match inside "Tie", while "B=" still matches "B=100000"."""
    word = re.compile(r"[A-Za-z0-9_]")
    pat = re.escape(phrase)
    if phrase and word.match(phrase[0]):
        pat = r"(?<![A-Za-z0-9_])" + pat
    if phrase and word.match(phrase[-1]):
        pat = pat + r"(?![A-Za-z0-9_])"
    return re.search(pat, text) is not None


def na_to_none(x):
    if x == "NA":
        return None
    if isinstance(x, dict):
        return {k: na_to_none(v) for k, v in x.items()}
    if isinstance(x, list):
        return [na_to_none(v) for v in x]
    return x


def fmt(x):
    """Language-independent text for a value inside a failure key (the R twin prints the same)."""
    if x is None:
        return "null"
    if isinstance(x, bool):
        return "true" if x else "false"
    if isinstance(x, (int, float)):
        x = float(x)
        if math.isnan(x):
            return "NaN"
        if math.isinf(x):
            return "Inf" if x > 0 else "-Inf"
        return format(x, ".10g")
    if isinstance(x, str):
        return x[:200]
    if isinstance(x, dict):
        return "{" + ",".join(sorted(x)) + "}"
    if isinstance(x, list):
        if all(not isinstance(v, (list, dict)) for v in x):
            return "[" + ",".join(fmt(v) for v in x[:20]) + ("" if len(x) <= 20 else f",...({len(x)})") + "]"
        return f"[{len(x)}]"
    return str(x)[:200]


WARNING_SEP = " >> "   # joins warnings, in the order raised, inside a warning_order key


def order_key(warns):
    """The warnings in the order raised, joined by WARNING_SEP. A backslash and ">>" inside a warning
    are escaped first, so two different orders never give the same key."""
    return WARNING_SEP.join(w.replace("\\", "\\\\").replace(">>", "\\>>") for w in warns)

FULL_MAX = 300   # a longer full rendering is replaced by its sha1


def fmt_full(x):
    """Every value inside x (nested fields and elements, untruncated; numbers to 10 significant
    digits) as language-independent text, for failure keys: any change in x at that precision
    changes the key. Text with a newline (report output)
    is its sha1; a rendering longer than FULL_MAX is replaced by its sha1. The R twin is sf_fmt_full."""
    def sha1(t):
        return hashlib.sha1(t.encode("utf-8")).hexdigest()

    def go(v):
        if isinstance(v, dict):
            return "{" + ",".join(f"{k}:{go(v[k])}" for k in sorted(v)) + "}"
        if isinstance(v, list):
            return "[" + ",".join(go(e) for e in v) + "]"
        if isinstance(v, str):
            return "text sha1 " + sha1(v) if "\n" in v else v
        return fmt(v)
    s = go(x)
    return s if len(s) <= FULL_MAX else "sha1 " + sha1(s)


def failure_key(keys):
    """Readable, language-independent identity of a failure: one line per failing component,
    "component|item|item...", with items sorted. Built identically by the R twin."""
    lines = []
    for k in keys:
        items = []
        for part in k[1:]:
            items += sorted(part) if isinstance(part, list) else [str(part)]
        lines.append("|".join([k[0]] + items))
    return "\n".join(lines)


def _first_line_diff(a, b):
    la, lb = a.split("\n"), b.split("\n")
    i = next((i for i, (x, y) in enumerate(zip(la, lb)) if x != y), min(len(la), len(lb)))
    return (f"report line {i}: expected={la[i] if i < len(la) else '<end>'!r} "
            f"got={lb[i] if i < len(lb) else '<end>'!r}")


def classify(case, ref, out):
    """Compare outcome `out` with target `ref`. Returns a dict:
      failures:    [(component, detail), ...] for every failing component
                   (decode_error, status, error_text, value, warnings, warning_order)
      fingerprint: identifies the exact failure -- including the values and, for report(), a hash
                   of the whole text -- so a recorded known failure that changes in any way (fixed,
                   partly fixed, or broken further) is noticed."""
    fails, keys = [], []
    if out.get("status") == "decode_error":
        fails.append(("decode_error", out["error"])); keys.append(["decode_error"])
    elif ref.get("status") != out.get("status"):
        got = literal_norm(str(out.get("error", "")))
        fails.append(("status", f"expected {ref.get('status')}, got {out.get('status')}: {got[:140]}"))
        keys.append(["status", out.get("status"), got] + ([fmt_full(na_to_none(out["value"]))] if out.get("status") == "ok" else []))
    elif ref["status"] == "error":
        got = literal_norm(out["error"])
        if "error_contains" in ref:
            missing = [p for p in ref["error_contains"] if not contains_phrase(out["error"], p)]
            if missing:
                fails.append(("error_text", f"lacks {missing}: {out['error'][:140]}")); keys.append(["error_text", got])
        elif literal_norm(ref["error"]) != got:
            fails.append(("error_text", f"expected: {ref['error'][:140]} | got: {out['error'][:140]}"))
            keys.append(["error_text", got])
    elif ref["status"] == "ok":
        rv, ov = na_to_none(ref["value"]), na_to_none(out["value"])
        if isinstance(rv, str) and isinstance(ov, str) and "\n" in rv + ov:      # report() text
            if rv != ov:
                fails.append(("value", _first_line_diff(rv, ov)))
                keys.append(["value", "text sha1 " + hashlib.sha1(ov.encode("utf-8")).hexdigest()])
        else:
            det = []
            if isinstance(rv, dict) and isinstance(ov, dict) and sorted(rv) != sorted(ov):
                det.append(("<fields>", "fields", rv, ov))
            det += sf_parity.compare(rv, ov)
            if det:
                fails.append(("value", "; ".join(f"{p} [{k}]" for p, k, _e, _a in det[:6]) +
                              f" (first: expected={fmt(det[0][2])} got={fmt(det[0][3])})"))
                # <fields> lists only the field names: each differing field is its own item, and fields that
                # agree must not enter the key (their last digits can vary by machine).
                keys.append(["value", sorted({f"{p} [{k}] {(fmt if k == 'fields' else fmt_full)(e)} -> "
                                              f"{(fmt if k == 'fields' else fmt_full)(a)}" for p, k, e, a in det})])
    rw, ow = ref.get("warnings") or [], out.get("warnings") or []
    if sorted(rw) != sorted(ow):
        missing = sorted({w for w in rw if rw.count(w) > ow.count(w)})
        extra = sorted({w for w in ow if ow.count(w) > rw.count(w)})
        fails.append(("warnings", f"missing: {[w[:90] for w in missing]} | extra: {[w[:90] for w in extra]}"))
        keys.append(["warnings", [f"missing {rw.count(w) - ow.count(w)}x: {w}" for w in missing],
                     [f"extra {ow.count(w) - rw.count(w)}x: {w}" for w in extra]])
    elif list(rw) != list(ow):   # the same warnings, raised in a different order
        fails.append(("warning_order", " > ".join(w[:60] for w in ow)))
        keys.append(["warning_order", order_key(ow)])
    return {"failures": fails, "fingerprint": failure_key(keys) if fails else None}


def known_verdict(known, verdict):
    """The test's decision for one case, given its recorded known failure (None if it has none) and
    classify()'s verdict: "pass" (no known failure, none now), "fail" (no known failure, one now),
    "xfail" (exactly the recorded failure), "fixed" (recorded, but it now meets its target) or
    "changed" (recorded, but now fails differently). Only "pass" and "xfail" are acceptable.
    The R twin is sf_known_verdict."""
    if known is None:
        return "fail" if verdict["failures"] else "pass"
    if not verdict["failures"]:
        return "fixed"
    return "xfail" if verdict["fingerprint"] == known else "changed"


def known_problem(decision, where, known, verdict, lang):
    """The failure message for a decision from known_verdict(), or None when it is acceptable
    ("pass" or "xfail"). Any other value, including an unknown one, is a problem. Both test files
    fail on any message, so this is the one place the decision is turned into a result. The R twin
    is sf_known_problem."""
    if decision in ("pass", "xfail"):
        return None
    if decision == "fail":
        return f"{where}: " + "; ".join(f"{c}: {d}" for c, d in verdict["failures"])
    if decision == "fixed":
        return f"{where} now meets its target in {lang}: rebuild the fixture"
    if decision == "changed":
        return f"{where}: known failure changed.\n  was: {known}\n  now: {verdict['fingerprint']}"
    return f"{where}: unknown decision {decision!r}"
