# Exact-sum primitives against the shared fixture parity/fixtures/primitives.json (parity/PARITY.md 8.7.5).
#
# The expected values come from an independent reference (exact rational arithmetic) written by
# parity/tools/make_primitive_cases.py; the Python twin of this test reads the same file. Values are stored
# as Python float.hex() strings, read with as.numeric() and compared with identical(num.eq = FALSE), which
# sees the sign of zero. Step 1 tests the `sum`, `frexp_e` and `pow2` kinds; the other kinds are tested as
# their primitives arrive. `parity/` is not in the built package, so this file skips under R CMD check.

primitives_path <- testthat::test_path("..", "..", "parity", "fixtures", "primitives.json")

primitive_records <- function(kind) {
  recs <- jsonlite::fromJSON(primitives_path, simplifyVector = FALSE)$records
  Filter(function(r) identical(r$kind, kind), recs)
}

test_that(".xsum() matches every sum record bit for bit", {
  skip_if_not(file.exists(primitives_path), "parity fixtures not present")
  recs <- primitive_records("sum")
  expect_gt(length(recs), 500)
  bad <- 0L
  for (rec in recs) {
    x <- as.numeric(unlist(rec$inputs$x))
    got <- selectionfragility:::.xsum(x)
    want <- as.numeric(rec$expected$s)
    # A NaN result only needs to be NaN: the sign bit of a computed NaN is not guaranteed across platforms.
    ok <- if (is.nan(want)) is.nan(got) else identical(got, want, num.eq = FALSE)
    if (!ok) bad <- bad + 1L
  }
  expect_identical(bad, 0L)
})

test_that(".frexp_e() and .p2() match every record", {
  skip_if_not(file.exists(primitives_path), "parity fixtures not present")
  fx <- primitive_records("frexp_e")
  expect_gt(length(fx), 1000)
  bad_e <- sum(vapply(fx, function(r) {
    selectionfragility:::.frexp_e(as.numeric(r$inputs$m)) != r$expected$e
  }, TRUE))
  expect_identical(bad_e, 0L)
  pw <- primitive_records("pow2")
  expect_setequal(vapply(pw, function(r) as.integer(r$inputs$k), 1L), -1074:1023)
  bad_p <- sum(vapply(pw, function(r) {
    !identical(selectionfragility:::.p2(r$inputs$k), as.numeric(r$expected$p), num.eq = FALSE)
  }, TRUE))
  expect_identical(bad_p, 0L)
})

test_that(".scale_weights(), .xmean(), .xvar(), .xmedian() and .xwmean() match every record", {
  skip_if_not(file.exists(primitives_path), "parity fixtures not present")
  same <- function(a, b) if (is.nan(b)) is.nan(a) else identical(a, b, num.eq = FALSE)
  num <- function(h) as.numeric(unlist(h))
  for (kind in c("scale_weights", "mean", "var", "median", "wmean")) {
    recs <- primitive_records(kind)
    expect_gt(length(recs), 50)
    bad <- 0L
    for (r in recs) {
      i <- r$inputs
      ok <- switch(kind,
        scale_weights = identical(selectionfragility:::.scale_weights(num(i$w)), num(r$expected$u), num.eq = FALSE),
        mean = same(selectionfragility:::.xmean(num(i$x)), as.numeric(r$expected$v)),
        var = same(selectionfragility:::.xvar(num(i$x)), as.numeric(r$expected$v)),
        median = same(selectionfragility:::.xmedian(num(i$x)), as.numeric(r$expected$v)),
        wmean = {
          u <- selectionfragility:::.scale_weights(num(i$w))
          same(selectionfragility:::.xwmean(num(i$x), u, selectionfragility:::.xsum(u)), as.numeric(r$expected$v))
        })
      if (!ok) bad <- bad + 1L
    }
    expect_identical(bad, 0L, info = kind)
  }
})

test_that("every kstar record runs through both cores (removed periods 1-based in R)", {
  skip_if_not(file.exists(primitives_path), "parity fixtures not present")
  num <- function(h) as.numeric(unlist(h))
  recs <- primitive_records("kstar")
  expect_gt(length(recs), 200)
  bad <- 0L
  for (r in recs) {
    la <- num(r$inputs$la); lb <- num(r$inputs$lb); w <- num(r$inputs$w)
    k <- as.integer(r$expected$k); removed <- as.integer(unlist(r$expected$removed)) + 1L
    p <- selectionfragility:::.breakdown_number_core(la, lb, w)
    d <- selectionfragility:::.decision_breakdown_core(list(a = la, b = lb), w, "a")
    if (!identical(p$k, k) || !identical(p$removed, removed) || !identical(d$k, k) ||
        !identical(d$removed, removed) || !identical(d$binding_opponent, "b")) bad <- bad + 1L
  }
  expect_identical(bad, 0L)
})
