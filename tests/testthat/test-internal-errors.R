# The internal error (parity/PARITY.md 8.7.2) must pass through the report() and compare() sites that
# turn ordinary errors into "not available" output; each site is checked with a planted internal error.
# The Python twin is tests/test_internal_errors.py.

panel_ok <- function() loss_panel(list(a = c(1, 1.2, 0.9, 1.1, 1.0, 1.3), b = c(2, 2.1, 1.9, 2.2, 2.0, 2.3)))
planted <- function(...) selectionfragility:::.internal_error("planted")

test_that("report() lets an internal error through each of its three sites, checked one at a time", {
  # The sites call each other (resolution_report() calls mcb_bound() and the MCS), so each site is isolated:
  # the error is planted at one and the other two return their real, precomputed results.
  p <- panel_ok()
  L <- p$losses; w <- p$weights
  real <- list(
    .run_mcs_arch = suppressWarnings(selectionfragility:::.run_mcs_arch(L, alpha = 0.10, w = w, seed = 0)),
    resolution_report = suppressWarnings(resolution_report(L, w, alpha = 0.05, power = 0.80, mcs_alpha = 0.10,
                                                           mcs_seed = 0)),
    mcb_bound = mcb_bound(L, w))
  for (site in names(real)) {
    stubs <- lapply(names(real), function(fn) if (fn == site) planted else local({ v <- real[[fn]]; function(...) v }))
    names(stubs) <- names(real)
    local({
      do.call(testthat::local_mocked_bindings, c(stubs, .package = "selectionfragility"))
      expect_error(suppressWarnings(report(p)), class = "selectionfragility_internal_error", info = site)
    })
  }
})

test_that("compare() lets an internal error from its MCS site through", {
  prev <- panel_ok()
  curr <- panel_ok()
  testthat::local_mocked_bindings(.run_mcs_arch = planted, .package = "selectionfragility")
  expect_error(suppressWarnings(compare(prev, curr)), class = "selectionfragility_internal_error")
})

test_that("an ordinary error at those sites is still turned into output", {
  testthat::local_mocked_bindings(mcb_bound = function(...) stop("ordinary"), .package = "selectionfragility")
  out <- suppressWarnings(report(panel_ok()))
  expect_true(any(grepl("MCB bound: not available -- ordinary", capture.output(print(out)), fixed = TRUE)))
})
