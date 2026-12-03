# Regression tests for the 2026-12-01 pre-release review fixes (twin of Python's
# tests/test_pre_release_guards.py).
#   (1) mcs() transpose guard: a K x T (models-as-rows) matrix -- the natural wrong orientation -- must warn.
#   (2) report()'s MCB-bound line is framed as an upper bound only when the edge is NOT resolved, and as the
#       confident "may be as large as" phrasing only when it IS resolved.

test_that("mcs() warns on a transposed (K > T) matrix", {
  set.seed(0)
  TxK <- matrix(abs(rnorm(150, 1, 0.3)) + 0.1, nrow = 30, ncol = 5)  # correct 30 x 5
  KxT <- t(TxK)                                                       # transposed 5 x 30
  ww <- character(0)
  withCallingHandlers(
    suppressMessages(mcs(KxT, alpha = 0.10, B = 500, seed = 0)),
    warning = function(cond) { ww[[length(ww) + 1]] <<- conditionMessage(cond); invokeRestart("muffleWarning") }
  )
  expect_true(any(grepl("transposed", ww) & grepl("K > T", ww)))
})

test_that("mcs() does not emit the transpose warning on a correct T x K matrix", {
  set.seed(0)
  TxK <- matrix(abs(rnorm(150, 1, 0.3)) + 0.1, nrow = 30, ncol = 5)
  ww <- character(0)
  withCallingHandlers(
    suppressMessages(mcs(TxK, alpha = 0.10, B = 500, seed = 0)),
    warning = function(cond) { ww[[length(ww) + 1]] <<- conditionMessage(cond); invokeRestart("muffleWarning") }
  )
  expect_false(any(grepl("transposed", ww)))
})

test_that("report() frames the MCB bound as an upper limit only when the edge is unresolved", {
  L <- list(
    ar1    = c(1.00, 0.98, 1.02, 1.01, 0.99, 1.03, 0.97, 1.00, 1.02, 0.98),
    nbeats = c(0.90, 0.88, 0.92, 0.91, 0.89, 0.93, 0.87, 0.90, 2.60, 0.88),
    ets    = c(1.20, 1.18, 1.22, 1.21, 1.19, 1.23, 1.17, 1.20, 1.22, 1.18)
  )
  out <- suppressWarnings(capture.output(cat(report(loss_panel(L)))))
  mcb <- grep("MCB bound", out, value = TRUE)
  expect_length(mcb, 1)
  expect_true(grepl("upper", mcb, ignore.case = TRUE) & grepl("does NOT establish", mcb))
  expect_false(grepl("may be as large as", mcb))
})

test_that("report() keeps the confident MCB phrasing when the edge is resolved", {
  set.seed(1)
  good <- abs(rnorm(60, 1, 0.02))
  out <- suppressWarnings(capture.output(cat(report(loss_panel(list(good = good, bad = good + 0.5))))))
  mcb <- grep("MCB bound", out, value = TRUE)
  expect_length(mcb, 1)
  expect_true(grepl("may be as large as", mcb))
})
