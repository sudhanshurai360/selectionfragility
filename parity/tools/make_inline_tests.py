"""Write the never-skipping primitive tests (exact sum and step 2) of both packages (PARITY.md 8.7.5) from primitives.json.

    python make_inline_tests.py <python_repo> <r_repo> [<r_repo> ...] [--md5-out <file>]

writes <python_repo>/tests/test_xsum_inline.py and each <r_repo>/tests/testthat/test-xsum-inline.R (the
public R repo and the dev mirror), and parity/tools/inline_tests.md5, the R file's checksum, which the R file
checks itself against (so a hand edit in an R repository fails). The records
are copied from parity/fixtures/primitives.json (so R CMD check, CRAN and the Python sdist, which lack
parity/, still test the primitives); expected pass counts come from the reference model
(primitives_reference.model_pass_count), never from the package. Re-run after the fixture changes; the
tests also check that every copied record is still in the fixture.
"""
import json
import os
import sys

import numpy as np

import primitives_reference as R

HERE = os.path.dirname(os.path.abspath(__file__))
FIXTURE = os.path.join(HERE, "..", "fixtures", "primitives.json")

# Records chosen by index among the `sum` records (0-based), each with the family it must have. They kill
# the planted bugs that small per-family records miss (step-1 mutation review, 2026-11-21).
VALUE_PICKS = {490: "rescale_trigger", 473: "rescale_trigger", 197: "half_ulp_ties",
               564: "cert_exit_midpoint", 655: "same_sign_near_max"}
PASS_PICKS = {530: "cert_exit_midpoint", 446: "rescale_trigger", 188: "exponent_range"}
FREXP_INPUTS = ["0x0.0000000000001p-1022", "0x1.0000000000000p-1022", "0x1.0000000000000p+0",
                "0x1.fffffffffffffp+1022", "0x1.0000000000000p+1023", "0x1.fffffffffffffp+1023"]
POW2_KS = [-1074, -1073, -1023, -1022, -1, 0, 1, 1022, 1023]


def _floats(hexes):
    return np.array([float.fromhex(h) for h in hexes], dtype=float)


def _rescales(x):
    m = float(np.max(np.abs(x)))
    return m > 0 and np.isfinite(m) and R.ceil_log2(len(x) + 2) + R.ceil_log2(m) > 1022


STEP2_KINDS = ("scale_weights", "mean", "var", "median", "wmean")


def pick_step2(records):
    """One short record per (kind, family) of the step-2 primitives: (kind, family, x, w, expected list)."""
    out, seen = [], set()
    for r in records:
        k, fam = r["kind"], r["family"]
        if k not in STEP2_KINDS or (k, fam) in seen:
            continue
        i = r["inputs"]
        if len(i.get("x", i.get("w"))) > 12:
            continue
        seen.add((k, fam))
        exp = r["expected"]["u"] if k == "scale_weights" else [r["expected"]["v"]]
        out.append((k, fam, i.get("x", []), i.get("w", []), exp))
    assert {k for k, *_ in out} == set(STEP2_KINDS), "every step-2 kind needs an inline record"
    return out


def pick_kstar(records):
    """One short record per kstar family: (family, la, lb, w, k, removed 0-based)."""
    out, seen = [], set()
    for r in records:
        if r["kind"] != "kstar" or r["family"] in seen or len(r["inputs"]["la"]) > 12:
            continue
        seen.add(r["family"])
        i, e = r["inputs"], r["expected"]
        out.append((r["family"], i["la"], i["lb"], i["w"], e["k"], e["removed"]))
    assert len(out) >= 8, "need inline kstar records across the families"
    return out


def pick(records):
    sums = [r for r in records if r["kind"] == "sum"]
    chosen, seen = [], {}
    for r in sums:  # up to three short records per family
        if len(r["inputs"]["x"]) <= 24 and seen.get(r["family"], 0) < 3:
            seen[r["family"]] = seen.get(r["family"], 0) + 1
            chosen.append(r)
    for i, fam in VALUE_PICKS.items():
        assert sums[i]["family"] == fam, (i, sums[i]["family"])
        if sums[i] not in chosen:
            chosen.append(sums[i])
    assert sum(_rescales(_floats(r["inputs"]["x"])) for r in chosen if r["inputs"]["x"]
               and "nan" not in r["inputs"]["x"] and not any("inf" in h for h in r["inputs"]["x"])) >= 1  # #490; #473 sits on the trigger boundary
    boundary = [r for r in chosen if r["family"] == "rescale_trigger_boundary"]
    pow2_len = [r for r in boundary if ((len(r["inputs"]["x"]) + 2) & (len(r["inputs"]["x"]) + 1)) == 0
                and float.fromhex(r["expected"]["s"]) != 0.0]
    assert pow2_len, "need a plain-path trigger-boundary record with n + 2 a power of two (n = 6)"
    passes = []
    for i, fam in PASS_PICKS.items():
        r = sums[i]
        assert r["family"] == fam, (i, r["family"])
        x = _floats(r["inputs"]["x"])
        assert R.model_S(x).hex() == r["expected"]["s"]
        passes.append((fam, r["inputs"]["x"], r["expected"]["s"], int(R.model_pass_count(x))))
    frexp = [(r["inputs"]["m"], r["expected"]["e"]) for r in records
             if r["kind"] == "frexp_e" and r["inputs"]["m"] in FREXP_INPUTS]
    pow2 = [(r["inputs"]["k"], r["expected"]["p"]) for r in records
            if r["kind"] == "pow2" and r["inputs"]["k"] in POW2_KS]
    assert len(frexp) == len(FREXP_INPUTS) and len(pow2) == len(POW2_KS)
    return [(r["family"], r["inputs"]["x"], r["expected"]["s"]) for r in chosen], passes, frexp, pow2


PY_HEAD = '''"""Exact-sum checks that never skip (PARITY.md 8.7.5). WRITTEN BY parity/tools/make_inline_tests.py
from parity/fixtures/primitives.json; do not edit by hand. The records keep R CMD check, CRAN and the sdist
(which lack parity/) testing the primitives; the hand-written checks below cover the pass counter, the
certified early exit's schedule and bracket, the branch dispatch, and two run-time tripwires."""
import json
import os

import numpy as np
import pytest

from selection_fragility import _exact

'''

PY_TAIL = '''
FIXTURE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "parity", "fixtures", "primitives.json")


def _floats(hexes):
    return np.array([float.fromhex(h) for h in hexes], dtype=float)


@pytest.mark.parametrize("branch", [None, "fsum", "extract"])
def test_inline_sum_records(branch):
    for fam, x, s in SUM_RECORDS + [r[:3] for r in PASS_RECORDS]:
        assert _exact._xsum(_floats(x), _branch=branch).hex() == s, fam


def test_inline_frexp_and_p2_records():
    for m, e in FREXP_RECORDS:
        assert _exact._frexp_e(float.fromhex(m)) == e, m
    for k, p in POW2_RECORDS:
        assert _exact._p2(k).hex() == p, k


@pytest.mark.parametrize("branch", [None, "fsum", "extract"])
def test_rescale_and_largest_values(branch):
    big, dmax = float.fromhex("0x1p1023"), float.fromhex("0x1.fffffffffffffp+1023")
    assert _exact._xsum(np.array([big, 10.0, -big]), _branch=branch) == 10.0
    assert _exact._xsum(np.array([dmax]), _branch=branch) == dmax


@pytest.mark.skipif(not os.path.exists(FIXTURE), reason="parity fixtures not present")
def test_inline_records_appear_in_the_fixture():
    with open(FIXTURE, encoding="utf-8") as fh:
        recs = json.load(fh)["records"]
    have = {("sum", tuple(r["inputs"]["x"]), r["expected"]["s"]) for r in recs if r["kind"] == "sum"}
    have |= {("frexp_e", r["inputs"]["m"], r["expected"]["e"]) for r in recs if r["kind"] == "frexp_e"}
    have |= {("pow2", r["inputs"]["k"], r["expected"]["p"]) for r in recs if r["kind"] == "pow2"}
    for fam, x, s in SUM_RECORDS + [r[:3] for r in PASS_RECORDS]:
        assert ("sum", tuple(x), s) in have, fam
    for m, e in FREXP_RECORDS:
        assert ("frexp_e", m, e) in have, m
    for k, p in POW2_RECORDS:
        assert ("pow2", k, p) in have, k
    step2 = {(r["kind"], r["family"], tuple(r["inputs"].get("x", [])), tuple(r["inputs"].get("w", [])),
              tuple(r["expected"]["u"] if r["kind"] == "scale_weights" else [r["expected"]["v"]]))
             for r in recs if r["kind"] in ("scale_weights", "mean", "var", "median", "wmean")}
    for kind, fam, x, w, exp in STEP2_RECORDS:
        assert (kind, fam, tuple(x), tuple(w), tuple(exp)) in step2, (kind, fam)
    kst = {(r["family"], tuple(r["inputs"]["la"]), tuple(r["inputs"]["lb"]), tuple(r["inputs"]["w"]),
            r["expected"]["k"], tuple(r["expected"]["removed"])) for r in recs if r["kind"] == "kstar"}
    for fam, la, lb, w, k, removed in KSTAR_RECORDS:
        assert (fam, tuple(la), tuple(lb), tuple(w), k, tuple(removed)) in kst, fam


def _g5_m1_times_w():
    T = 60000
    t = np.arange(1, T + 1)
    w = np.empty(T)
    w[-1] = 1.0
    r = float.fromhex("0x1.fae147ae147aep-1")  # 0.99, never a typed decimal
    for i in range(T - 2, -1, -1):  # an explicit loop, never cumprod or **
        w[i] = w[i + 1] * r
    m1 = 1 + 1 / 100 + ((7919 * t + 104729 * 1) % 1009) / 1009 - 0.5
    return m1 * w


def _pads(p):
    out = []
    for i in range(p):
        big = float.fromhex(f"0x1p{900 - 60 * i}")
        out += [big, -big]
    return out


def test_certified_exit_pass_counts():
    _exact._xsum(_g5_m1_times_w())
    assert _exact._XSUM_PASSES == 2
    tiny = float.fromhex("0x1p-100")
    for n in (12, 300, 60000):
        _exact._xsum(np.array([1.0] + [tiny] * (n - 1)), _branch="extract")
        assert _exact._XSUM_PASSES == 1, n
    for p, k in ((2, 3), (3, 4), (4, 6), (7, 8)):  # p = 4 tells "check every pass" from the schedule
        _exact._xsum(np.array(_pads(p) + [1.0] + [tiny] * 297), _branch="extract")
        assert _exact._XSUM_PASSES == k, p
    for fam, x, s, k in PASS_RECORDS:  # expected counts from the reference model
        _exact._xsum(_floats(x), _branch="extract")
        assert _exact._XSUM_PASSES == k, fam


def test_pass_counter_resets_and_branch_dispatch():
    _exact._xsum(np.array([1.0, 2.0]), _branch="extract")
    assert _exact._XSUM_PASSES >= 1
    _exact._xsum(np.array([]))
    assert _exact._XSUM_PASSES == 0
    _exact._xsum(np.array([1.0, 2.0]), _branch="extract")
    _exact._xsum(np.array([1.0, 2.0]))  # n < 256: the math.fsum branch
    assert _exact._XSUM_PASSES == 0
    _exact._xsum(np.ones(255))
    assert _exact._XSUM_PASSES == 0
    _exact._xsum(np.ones(256))
    assert _exact._XSUM_PASSES >= 1


def test_certified_exit_brackets_downward():
    x = np.array([1.0] + [-float.fromhex("0x1p-56")] * 5)
    assert _exact._xsum(x, _branch="extract").hex() == "0x1.fffffffffffffp-1"


def test_argument_not_modified():
    for x in (np.array([1.0, float.fromhex("0x1p-60")] * 200), np.array([float.fromhex("0x1.8p1022"), 3.0])):
        before = x.copy()
        _exact._xsum(x, _branch="extract")
        _exact._xsum(x)
        assert np.array_equal(x, before)


@pytest.mark.parametrize("branch", [None, "fsum", "extract"])
def test_trigger_boundary_and_infinities(branch):
    p1019, tiny = float.fromhex("0x1p1019"), float.fromhex("0x0.0000000000001p-1022")
    # a + ceil_log2(m) is exactly 1022: the plain path, which keeps the 2^-1074 bit; n = 3 and n = 6 (n + 2 = 8,
    # a power of two, where ceil_log2(n + 2) and ceil_log2(n + 3) differ)
    assert _exact._xsum(np.array([p1019, -p1019, tiny]), _branch=branch) == tiny
    assert _exact._xsum(np.array([p1019, -p1019, tiny, 0.0, 0.0, 0.0]), _branch=branch) == tiny
    dmax = float.fromhex("0x1.fffffffffffffp+1023")
    assert _exact._xsum(np.array([dmax, dmax]), _branch=branch) == float("inf")
    assert _exact._xsum(np.array([float("inf"), -1.0]), _branch=branch) == float("inf")
    assert _exact._xsum(np.array([-float("inf")]), _branch=branch) == -float("inf")


def test_mx_at_a_power_of_two_length():
    # n + 2 = 4 is a power of two: Mx = 2, one pass (Mx one too large takes two)
    s = _exact._xsum(np.array([1.0, float.fromhex("0x1p-50")]), _branch="extract")
    assert s == 1.0 + float.fromhex("0x1p-50")
    assert _exact._XSUM_PASSES == 1


def test_p2_refuses_what_r_refuses():
    for bad in (1.5, 1024, -1075, float("nan"), float("inf"), -float("inf"), True, np.True_, "1", None):
        with pytest.raises(_exact.SelectionFragilityInternalError):
            _exact._p2(bad)


def test_helpers_and_sum_refuse_what_r_refuses():
    for bad in (0, -1.0, float("nan"), float("inf"), True, np.True_, "1", [2.0], np.array([2.0]), 10 ** 400):
        for helper in (_exact._frexp_e, _exact._ceil_log2):
            with pytest.raises(_exact.SelectionFragilityInternalError):
                helper(bad)
    for bad in (None, ["1"], np.array(["1"]), np.array([1 + 1j]), np.array([1.0, None], dtype=object)):
        with pytest.raises(_exact.SelectionFragilityInternalError):
            _exact._xsum(bad)
    for bad in ([[1.0, 2.0], [3.0]], bytearray(b"12"), memoryview(b"12"), np.ma.array([1.0, 2.0], mask=[0, 1])):
        with pytest.raises(_exact.SelectionFragilityInternalError):
            _exact._xsum(bad)
    assert _exact._xsum([1, 2]) == 3.0 and _exact._xsum(np.array([True, True])) == 2.0
    assert _exact._xsum(np.array([1, 2], dtype=np.uint8)) == 3.0
    assert _exact._frexp_e(np.float32(4.0)) == 3 and _exact._ceil_log2(np.int64(4)) == 2


@pytest.mark.parametrize("x", [[], [0.0], [float("nan")], [1.0, 2.0], [1.0] * 300])
def test_unknown_branch_is_refused_on_every_path(x):
    with pytest.raises(_exact.SelectionFragilityInternalError):
        _exact._xsum(np.array(x), _branch="bogus")


def test_internal_error_text_and_class():
    assert issubclass(_exact.SelectionFragilityInternalError, RuntimeError)
    with pytest.raises(_exact.SelectionFragilityInternalError) as err:
        _exact._p2(2000)
    assert str(err.value).startswith("selectionfragility internal error:")


@pytest.mark.parametrize("branch", [None, "fsum", "extract"])
def test_pass_counter_is_zero_for_all_zero_and_non_finite_input(branch):
    for x in ([0.0, -0.0, 0.0], [1.0, float("nan")], [float("inf"), 1.0], [float("inf"), -float("inf")],
              [-float("inf")]):
        _exact._xsum(np.array([1.0, 2.0]), _branch="extract")
        _exact._xsum(np.array(x), _branch=branch)
        assert _exact._XSUM_PASSES == 0, x


@pytest.mark.parametrize("branch", [None, "fsum", "extract"])
def test_inline_step2_records(branch):
    for kind, fam, x, w, exp in STEP2_RECORDS:
        if kind == "scale_weights":
            got = [v.hex() for v in _exact._scale_weights(_floats(w))]
        elif kind == "mean":
            got = [_exact._xmean(_floats(x), _branch=branch).hex()]
        elif kind == "var":
            got = [_exact._xvar(_floats(x), _branch=branch).hex()]
        elif kind == "median":
            got = [_exact._xmedian(_floats(x)).hex()]
        else:
            u = _exact._scale_weights(_floats(w))
            got = [_exact._xwmean(_floats(x), u, _exact._xsum(u, _branch=branch), _branch=branch).hex()]
        assert got == exp, (kind, fam)


def test_step2_hand_checks():
    with pytest.raises(ValueError, match="weights are all zero"):
        _exact._scale_weights([0.0, -0.0])
    assert list(_exact._scale_weights([1.0, 1.0, 0.0])) == [1.0, 1.0, 0.0]  # unit weights unchanged
    assert _exact._xvar([3.7] * 5) == 0.0 and _exact._xvar([1e300, -1e300, 1e300]) == float("inf")
    assert _exact._xmedian([-0.0, 0.0]).hex() == "0x0.0p+0" and _exact._xmedian([3.0, 1.0, 2.0]) == 2.0
    for bad in ([float("nan"), 1.0], [float("inf"), 1.0]):
        with pytest.raises(_exact.SelectionFragilityInternalError):
            _exact._scale_weights(bad)
    # Expected values from the independent reference (parity/tools/primitives_reference.py):
    h = float.fromhex
    assert [v.hex() for v in _exact._scale_weights([-4.0, 1.0])] == ["-0x1.0000000000000p+0", "0x1.0000000000000p-2"]
    assert _exact._xwmean([2.0, 2.0], [1.0, 1.0], 4.0) == 1.0  # su is used, not recomputed
    assert _exact._xvar([h("0x1.1c37937e07ffdp+53"), h("0x1.1c37937e08000p+53")]).hex() == "0x1.2000000000000p+4"
    assert _exact._xvar([h(v) for v in ("0x1.7ffffffffffffp+1", "0x1.8p+1", "0x1.7fffffffffffep+1",
                                        "0x1.7ffffffffffffp+1", "0x1.8000000000002p+1",
                                        "0x1.7fffffffffffdp+1")]).hex() == "0x1.7bbbbbbbbbbbcp-101"
    assert _exact._xvar([h("0x1.7ffffffffffffp+1"), h("0x1.7ffffffffffffp+1"),
                         h("0x1.7fffffffffffdp+1")]).hex() == "0x1.5555555555556p-102"
    assert _exact._xmedian([5e-324, 5e-324]) == 5e-324  # (a + b) / 2, not a / 2 + b / 2
    assert _exact._xmedian([h("0x1.9d0b6a9p-2"), h("0x1.52541698p-48")]).hex() == "0x1.9d0b6a9000055p-3"
    with np.errstate(all="raise"):
        assert _exact._xwmean([1e300], [1e300], 1.0) == float("inf")
    with np.errstate(all="raise"):  # a caller's strict numpy settings change nothing, as in R
        assert _exact._scale_weights([1e300, 1e-300])[1] == 0.0 and _exact._xvar([1e-170, 0.0]) == 0.0
        assert _exact._xmedian([5e-324, 0.0]) == float.fromhex("0x0.0000000000001p-1022") / 2
        assert _exact._xwmean([1e-300], [1e-300], 1.0) == 0.0 and _exact._xsum([1e308, 1e308]) == float("inf")


def test_inline_kstar_records_through_both_cores():
    import importlib
    frag = importlib.import_module("selection_fragility.fragility")
    for fam, la, lb, w, k, removed in KSTAR_RECORDS:
        la_, lb_, w_ = _floats(la), _floats(lb), _floats(w)
        assert tuple(frag._breakdown_number_core(la_, lb_, w_)) == (k, removed), fam
        assert frag._decision_breakdown_core({"a": la_, "b": lb_}, w_, "a")[:3] == (k, "b", removed), fam


def test_tripwires_gradual_underflow_and_no_x87_double_rounding():
    tiny = float.fromhex("0x1p-1060")
    assert tiny * 0.5 > 0
    assert (np.array([tiny]) * 0.5)[0] > 0
    one, a, b, c = 1.0, float.fromhex("0x1p-53"), float.fromhex("0x1p-105"), float.fromhex("0x1p-52")
    assert one + (a + b) == one + c
'''

R_HEAD = '''# Exact-sum checks that never skip (parity/PARITY.md 8.7.5). WRITTEN BY parity/tools/make_inline_tests.py
# from parity/fixtures/primitives.json; do not edit by hand. The records keep R CMD check and CRAN (which
# run without parity/) testing the primitives; the hand-written checks below cover the pass counter, the
# certified early exit's schedule and bracket, NA/NaN handling, and two run-time tripwires. Records are
# hex strings in Python's float.hex() form, which as.numeric() reads exactly (R on arm64, where long double
# is double, reads 0x1pK for K <= -1024 as 0, so subnormals use the 0x0.<hex>p-1022 form).

hx <- function(s) as.numeric(s)
# Bit-for-bit equality; a NaN result only needs to be NaN (a NaN's sign bit is not portable).
same <- function(a, b) if (is.nan(b)) is.nan(a) else identical(a, b, num.eq = FALSE)

'''

R_TAIL = '''
test_that("inline sum records match .xsum() bit for bit", {
  for (rec in c(sum_records, pass_records)) {
    expect_true(same(selectionfragility:::.xsum(hx(rec$x)), hx(rec$s)), info = rec$family)
  }
})

test_that("inline exponent and power-of-two records match", {
  for (rec in frexp_records) expect_identical(selectionfragility:::.frexp_e(hx(rec$m)), rec$e, info = rec$m)
  for (rec in pow2_records) expect_true(same(selectionfragility:::.p2(rec$k), hx(rec$p)), info = as.character(rec$k))
})

test_that("the rescaled path and the largest values", {
  big <- selectionfragility:::.p2(1023)
  dmax <- hx("0x1.fffffffffffffp+1023")
  expect_identical(selectionfragility:::.xsum(c(big, 10, -big)), 10)
  expect_identical(selectionfragility:::.xsum(dmax), dmax)
})

test_that("inline records appear in the shared fixture", {
  path <- testthat::test_path("..", "..", "parity", "fixtures", "primitives.json")
  skip_if_not(file.exists(path), "parity fixtures not present")
  recs <- jsonlite::fromJSON(path, simplifyVector = FALSE)$records
  key <- function(kind, a, b) paste(kind, paste(unlist(a), collapse = ","), b, sep = "|")
  have <- vapply(recs, function(r) switch(r$kind,
    sum = key("sum", r$inputs$x, r$expected$s),
    frexp_e = key("frexp_e", r$inputs$m, r$expected$e),
    pow2 = key("pow2", r$inputs$k, r$expected$p),
    ""), "")
  for (rec in c(sum_records, pass_records)) expect_true(key("sum", rec$x, rec$s) %in% have, info = rec$family)
  for (rec in frexp_records) expect_true(key("frexp_e", rec$m, rec$e) %in% have, info = rec$m)
  for (rec in pow2_records) expect_true(key("pow2", rec$k, rec$p) %in% have, info = as.character(rec$k))
  key2 <- function(kind, x, w, out) paste(kind, paste(unlist(x), collapse = ","), paste(unlist(w), collapse = ","),
                                          paste(unlist(out), collapse = ","), sep = "|")
  have2 <- vapply(Filter(function(r) r$kind %in% c("scale_weights", "mean", "var", "median", "wmean"), recs),
                  function(r) key2(r$kind, r$inputs$x, r$inputs$w,
                                   if (r$kind == "scale_weights") r$expected$u else r$expected$v), "")
  for (rec in step2_records) expect_true(key2(rec$kind, rec$x, rec$w, rec$out) %in% have2, info = rec$kind)
  keyk <- function(la, lb, w, k, rm) paste(paste(unlist(la), collapse = ","), paste(unlist(lb), collapse = ","),
                                            paste(unlist(w), collapse = ","), k, paste(unlist(rm), collapse = ","),
                                            sep = "|")
  havek <- vapply(Filter(function(r) r$kind == "kstar", recs),
                  function(r) keyk(r$inputs$la, r$inputs$lb, r$inputs$w, r$expected$k, r$expected$removed), "")
  for (rec in kstar_records) {
    expect_true(keyk(rec$la, rec$lb, rec$w, rec$k, rec$removed - 1L) %in% havek, info = rec$family)
  }
})

test_that("the certified early exit runs on the normative schedule (pass counts)", {
  st <- selectionfragility:::.xsum_state
  xsum <- selectionfragility:::.xsum
  p2 <- selectionfragility:::.p2
  T <- 60000
  w <- numeric(T)
  w[T] <- 1
  r <- hx("0x1.fae147ae147aep-1")  # 0.99, never a typed decimal
  for (i in (T - 1):1) w[i] <- w[i + 1] * r  # an explicit loop, never cumprod or ^
  t <- seq_len(T)
  m1 <- 1 + 1 / 100 + ((7919 * t + 104729 * 1) %% 1009) / 1009 - 0.5
  xsum(m1 * w)
  expect_identical(st$passes, 2L)
  for (n in c(12, 300, 60000)) {
    xsum(c(1, rep(p2(-100), n - 1)))
    expect_identical(st$passes, 1L, info = as.character(n))
  }
  pads <- function(p) unlist(lapply(seq_len(p) - 1L, function(i) c(p2(900 - 60 * i), -p2(900 - 60 * i))))
  for (pk in list(c(2L, 3L), c(3L, 4L), c(4L, 6L), c(7L, 8L))) {  # p = 4 tells "check every pass" apart
    xsum(c(pads(pk[1]), 1, rep(p2(-100), 297)))
    expect_identical(st$passes, pk[2], info = as.character(pk[1]))
  }
  for (rec in pass_records) {  # expected counts from the reference model
    xsum(hx(rec$x))
    expect_identical(st$passes, rec$k, info = rec$family)
  }
})

test_that("the pass counter resets", {
  st <- selectionfragility:::.xsum_state
  xsum <- selectionfragility:::.xsum
  xsum(c(1, 2))
  expect_true(st$passes >= 1L)
  xsum(numeric(0))
  expect_identical(st$passes, 0L)
  xsum(c(1, 2))
  xsum(c(1, NaN))
  expect_identical(st$passes, 0L)
})

test_that("NA wins over NaN in any order, NaN otherwise (8.1)", {
  xsum <- selectionfragility:::.xsum
  expect_identical(xsum(c(NaN, NA)), NA_real_)
  expect_identical(xsum(c(NA, NaN)), NA_real_)
  expect_identical(xsum(c(1, NA)), NA_real_)
  expect_true(is.nan(xsum(c(1, NaN))))
})

test_that("the certified early exit brackets downward", {
  x <- c(1, rep(-selectionfragility:::.p2(-56), 5))
  expect_true(same(selectionfragility:::.xsum(x), hx("0x1.fffffffffffffp-1")))
})

test_that("the rescale-trigger boundary, overflow and infinities", {
  xsum <- selectionfragility:::.xsum
  p2 <- selectionfragility:::.p2
  # a + ceil_log2(m) is exactly 1022: the plain path, which keeps the 2^-1074 bit; n = 3 and n = 6 (n + 2 = 8)
  expect_identical(xsum(c(p2(1019), -p2(1019), p2(-1074))), p2(-1074))
  expect_identical(xsum(c(p2(1019), -p2(1019), p2(-1074), 0, 0, 0)), p2(-1074))
  dmax <- hx("0x1.fffffffffffffp+1023")
  expect_identical(xsum(c(dmax, dmax)), Inf)
  expect_identical(xsum(c(Inf, -1)), Inf)
  expect_identical(xsum(-Inf), -Inf)
})

test_that("Mx at a power-of-two length, and the exponent helper's downward correction", {
  st <- selectionfragility:::.xsum_state
  p2 <- selectionfragility:::.p2
  # n + 2 = 4 is a power of two: Mx = 2, one pass (Mx one too large takes two)
  expect_identical(selectionfragility:::.xsum(c(1, p2(-50))), 1 + p2(-50))
  expect_identical(st$passes, 1L)
  # log2() rounds this value up to 101, so the guess must be corrected downward
  expect_identical(selectionfragility:::.frexp_e(hx("0x1.fffffffffffffp+100")), 101L)
})

test_that(".xsum() and the exponent helper refuse what Python refuses", {
  for (bad in list(NULL, "1", factor("10"), as.Date("2020-01-01"), 1 + 1i, list(1))) {
    expect_error(selectionfragility:::.xsum(bad), class = "selectionfragility_internal_error")
  }
  for (bad in list(0, -1, NaN, Inf, TRUE, "1", c(2, 3))) {
    expect_error(selectionfragility:::.frexp_e(bad), class = "selectionfragility_internal_error")
  }
  expect_identical(selectionfragility:::.xsum(1:3), 6)
  expect_identical(selectionfragility:::.xsum(c(TRUE, TRUE)), 2)
})

test_that("the internal error's text, and the counter on all-zero and non-finite input", {
  err <- tryCatch(selectionfragility:::.p2(2000), error = function(e) e)
  expect_s3_class(err, "selectionfragility_internal_error")
  expect_true(startsWith(conditionMessage(err), "selectionfragility internal error:"))
  st <- selectionfragility:::.xsum_state
  for (x in list(c(0, -0, 0), c(1, NaN), c(Inf, 1), c(Inf, -Inf), -Inf, c(1, NA))) {
    selectionfragility:::.xsum(c(1, 2))
    selectionfragility:::.xsum(x)
    expect_identical(st$passes, 0L)
  }
})

test_that(".msum() matches CPython's math.fsum, including its last partial", {
  msum <- selectionfragility:::.msum
  x <- hx(c("-0x1.0000000000001p-41", "-0x1.0000000000003p-20", "0x1.0000000000003p-20"))
  expect_true(same(msum(x), hx("-0x1.0000000000001p-41")))
  expect_true(same(msum(hx(c("0x1.0000000000000p+0", "0x1.0000000000000p-53", "0x1.0000000000000p-106"))),
                   hx("0x1.0000000000001p+0")))
})

test_that("this file is what parity/tools/make_inline_tests.py writes", {
  md5_path <- testthat::test_path("..", "..", "parity", "tools", "inline_tests.md5")
  skip_if_not(file.exists(md5_path), "parity tools not present")
  me <- testthat::test_path("test-xsum-inline.R")
  bytes <- readBin(me, "raw", file.size(me))
  tf <- tempfile()
  on.exit(unlink(tf))
  writeBin(bytes[bytes != as.raw(13L)], tf)  # line endings do not count
  want <- sub(" .*", "", grep("test-xsum-inline[.]R$", readLines(md5_path), value = TRUE))
  expect_identical(unname(tools::md5sum(tf)), want)
})

test_that(".p2() refuses anything but a whole number in -1074..1023", {
  p2 <- selectionfragility:::.p2
  for (bad in list(1.5, 1024, -1075, NA_real_, NaN, TRUE, "1", c(1, 2))) {
    expect_error(p2(bad), class = "selectionfragility_internal_error")
  }
})

test_that("inline step-2 records match .scale_weights(), .xmean(), .xvar(), .xmedian() and .xwmean()", {
  ns <- asNamespace("selectionfragility")
  for (rec in step2_records) {
    x <- hx(rec$x)
    got <- switch(rec$kind,
      scale_weights = ns$.scale_weights(hx(rec$w)),
      mean = ns$.xmean(x),
      var = ns$.xvar(x),
      median = ns$.xmedian(x),
      wmean = { u <- ns$.scale_weights(hx(rec$w)); ns$.xwmean(x, u, ns$.xsum(u)) })
    want <- hx(rec$out)
    expect_true(length(got) == length(want) && all(mapply(same, got, want)), info = paste(rec$kind, rec$family))
  }
})

test_that("step-2 hand checks", {
  ns <- asNamespace("selectionfragility")
  expect_error(ns$.scale_weights(c(0, -0)), "weights are all zero")
  expect_identical(ns$.scale_weights(c(1, 1, 0)), c(1, 1, 0))
  expect_identical(ns$.xvar(rep(3.7, 5)), 0)
  expect_identical(ns$.xvar(c(1e300, -1e300, 1e300)), Inf)
  expect_true(identical(ns$.xmedian(c(-0, 0)), 0, num.eq = FALSE))
  expect_identical(ns$.xmedian(c(3, 1, 2)), 2)
  for (bad in list(c(NaN, 1), c(Inf, 1), c(NA, 1))) {
    expect_error(ns$.scale_weights(bad), class = "selectionfragility_internal_error")
  }
  # Expected values from the independent reference (parity/tools/primitives_reference.py):
  expect_identical(ns$.scale_weights(c(-4, 1)), c(-1, 0.25))
  expect_identical(ns$.xwmean(c(2, 2), c(1, 1), 4), 1)  # su is used, not recomputed
  expect_identical(ns$.xvar(hx(c("0x1.1c37937e07ffdp+53", "0x1.1c37937e08000p+53"))), 18)
  expect_true(same(ns$.xvar(hx(c("0x1.7ffffffffffffp+1", "0x1.8p+1", "0x1.7fffffffffffep+1", "0x1.7ffffffffffffp+1",
                                 "0x1.8000000000002p+1", "0x1.7fffffffffffdp+1"))), hx("0x1.7bbbbbbbbbbbcp-101")))
  expect_true(same(ns$.xvar(hx(c("0x1.7ffffffffffffp+1", "0x1.7ffffffffffffp+1", "0x1.7fffffffffffdp+1"))),
                   hx("0x1.5555555555556p-102")))
  expect_identical(ns$.xmedian(rep(ns$.p2(-1074), 2)), ns$.p2(-1074))  # (a + b) / 2, not a / 2 + b / 2
  expect_true(same(ns$.xmedian(hx(c("0x1.9d0b6a9p-2", "0x1.52541698p-48"))), hx("0x1.9d0b6a9000055p-3")))
})

test_that("inline kstar records match both cores", {
  ns <- asNamespace("selectionfragility")
  for (rec in kstar_records) {
    la <- hx(rec$la); lb <- hx(rec$lb); w <- hx(rec$w)
    p <- ns$.breakdown_number_core(la, lb, w)
    d <- ns$.decision_breakdown_core(list(a = la, b = lb), w, "a")
    expect_identical(p$k, rec$k, info = rec$family)
    expect_identical(p$removed, rec$removed, info = rec$family)
    expect_identical(d$k, rec$k, info = rec$family)
    expect_identical(d$removed, rec$removed, info = rec$family)
    expect_identical(d$binding_opponent, "b", info = rec$family)
  }
})

test_that("tripwires: gradual underflow and no x87 double rounding", {
  expect_true(selectionfragility:::.p2(-1060) * 0.5 > 0)
  expect_true(1 + (hx("0x1.0000000000000p-53") + hx("0x1.0000000000000p-105")) == 1 + hx("0x1.0000000000000p-52"))
})
'''


def _rvec(xs):
    return "c(" + ", ".join(f'"{h}"' for h in xs) + ")" if xs else "character(0)"


def _rlist(name, items):
    return f"{name} <- list(\n" + ",\n".join(items) + "\n)\n"


def main(argv):
    args = list(argv[1:])
    md5_out = os.path.join(HERE, "inline_tests.md5")
    if "--md5-out" in args:  # the regeneration test writes it elsewhere
        i = args.index("--md5-out")
        md5_out = args[i + 1]
        del args[i:i + 2]
    py_repo, r_repos = args[0], args[1:]
    if not r_repos:
        raise SystemExit(__doc__)
    with open(FIXTURE, encoding="utf-8") as fh:
        records = json.load(fh)["records"]
    sums, passes, frexp, pow2 = pick(records)
    step2 = pick_step2(records)
    kstar = pick_kstar(records)
    py = (PY_HEAD + "SUM_RECORDS = [\n" + "".join(f"    {r!r},\n" for r in sums) + "]\n"
          + "PASS_RECORDS = [  # (family, x, expected sum, passes on the extract branch)\n"
          + "".join(f"    {r!r},\n" for r in passes) + "]\n"
          + "FREXP_RECORDS = [\n" + "".join(f"    {r!r},\n" for r in frexp) + "]\n"
          + "POW2_RECORDS = [\n" + "".join(f"    {r!r},\n" for r in pow2) + "]\n"
          + "STEP2_RECORDS = [  # (kind, family, x, w, expected)\n" + "".join(f"    {r!r},\n" for r in step2)
          + "]\n"
          + "KSTAR_RECORDS = [  # (family, la, lb, w, k, removed 0-based)\n" + "".join(f"    {r!r},\n" for r in kstar)
          + "]\n" + PY_TAIL)
    rs = (R_HEAD
          + _rlist("sum_records", [f'  list(family = "{f}", x = {_rvec(x)}, s = "{s}")' for f, x, s in sums])
          + _rlist("pass_records", [f'  list(family = "{f}", x = {_rvec(x)}, s = "{s}", k = {k}L)'
                                    for f, x, s, k in passes])
          + _rlist("frexp_records", [f'  list(m = "{m}", e = {e}L)' for m, e in frexp])
          + _rlist("pow2_records", [f'  list(k = {k}L, p = "{p}")' for k, p in pow2])
          + _rlist("step2_records", [f'  list(kind = "{k}", family = "{f}", x = {_rvec(x)}, w = {_rvec(w)}, '
                                     f'out = {_rvec(e)})' for k, f, x, w, e in step2])
          + _rlist("kstar_records", [f'  list(family = "{f}", la = {_rvec(la)}, lb = {_rvec(lb)}, w = {_rvec(w)}, '
                                     f'k = {k}L, removed = c({", ".join(str(i + 1) + "L" for i in rm)}))'
                                     .replace("removed = c()", "removed = integer(0)")
                                     for f, la, lb, w, k, rm in kstar]) + R_TAIL)
    with open(os.path.join(py_repo, "tests", "test_xsum_inline.py"), "w", encoding="utf-8") as fh:
        fh.write(py)
    import hashlib
    with open(md5_out, "w", encoding="utf-8", newline="\n") as fh:
        fh.write(hashlib.md5(rs.encode("utf-8")).hexdigest() + "  tests/testthat/test-xsum-inline.R\n")
    for r_repo in r_repos:
        with open(os.path.join(r_repo, "tests", "testthat", "test-xsum-inline.R"), "w", encoding="utf-8",
                  newline="\n") as fh:
            fh.write(rs)
    print(f"{len(sums)} sum records, {len(passes)} pass-count records, {len(frexp)} frexp, {len(pow2)} pow2, "
          f"{len(step2)} step-2, {len(kstar)} kstar")


if __name__ == "__main__":
    main(sys.argv)
