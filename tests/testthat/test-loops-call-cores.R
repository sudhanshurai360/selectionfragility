# Loops call cores (parity/PARITY.md 8.7.4): each loop calls its core once per iteration and never the
# validating public function, and a resample whose weights are all zero still raises exactly the existing
# message (H18). The Python twin is tests/test_loops_call_cores.py.

lc_L <- list(
  a = c(1.2, 0.9, 1.4, 1.1, 1.0, 1.3, 0.8, 1.2, 1.1, 1.5, 0.9, 1.0),
  b = c(1.1, 1.0, 1.5, 1.0, 1.2, 1.2, 0.9, 1.3, 1.0, 1.4, 1.0, 1.1),
  c = c(1.6, 1.4, 1.5, 1.3, 1.8, 1.2, 1.6, 1.4, 1.5, 1.9, 1.3, 1.6)
)

count_calls <- function(name, expr) {
  real <- get(name, envir = asNamespace("selectionfragility"))
  n <- 0L
  spy <- function(...) {
    n <<- n + 1L
    real(...)
  }
  do.call(testthat::local_mocked_bindings, c(stats::setNames(list(spy), name), .package = "selectionfragility",
                                             .env = environment()))
  force(expr)
  n
}

test_that("each loop calls its core once per iteration", {
  expect_identical(count_calls(".pooled_winner_core", winner_stability(lc_L, n_boot = 50)), 1L + 50L)
  expect_identical(count_calls(".champ_opp_contributions_core", pivot_agreement(lc_L, n_boot = 40)), 1L + 40L)
  p <- loss_panel(lc_L)
  # compare(): the observed champions go through pooled_winner() (also a core caller), then one per permutation
  n_plain <- count_calls(".pooled_winner_core", suppressWarnings(compare(p, p, n_perm = 1)))
  n_more <- count_calls(".pooled_winner_core", suppressWarnings(compare(p, p, n_perm = 31)))
  expect_identical(n_more - n_plain, 30L)
  expect_identical(count_calls(".pooled_winner_core", selection_regret(lc_L)), 12L)
  expect_identical(count_calls(".kstar_from", decision_breakdown(lc_L)), 2L)
  expect_identical(count_calls(".breakdown_number_core", certified_tied_subset(lc_L)), 2L)
})

test_that("loops never call the validating public functions", {
  refuse <- function(...) stop("a loop called a validating public function")
  testthat::local_mocked_bindings(pooled_winner = refuse, decision_breakdown = refuse, breakdown_number = refuse,
                                  .package = "selectionfragility")
  expect_no_error(winner_stability(lc_L, n_boot = 20))
  expect_no_error(pivot_agreement(lc_L, n_boot = 20))
  expect_no_error(selection_regret(lc_L))
  expect_no_error(certified_tied_subset(lc_L))
})

test_that("a zero-weight resample raises the existing message (H18)", {
  w <- c(1, rep(0, 11))  # some resamples miss the only weighted period
  expect_error(winner_stability(lc_L, w, n_boot = 200, block = 1),
               "^weights are all zero; at least one period must carry positive weight\\.$")
})
