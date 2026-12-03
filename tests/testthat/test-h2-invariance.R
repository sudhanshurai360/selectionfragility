# H2 weight-scale invariance (parity/PARITY.md 8.7.2 and 8.7.5): every weight-derived quantity uses
# u = w * 2^(1-e), so a call with w and the same call with w * 2^k give identical results -- every number
# (bit for bit), string and warning -- for k in -1060, -520, 300, on one-decimal losses and the same losses
# times 1e-20. Excluded: outputs that return the weights, and at -1060 the churn rate (S20 averages the
# unscaled w, which is subnormal there). The Python twin is tests/test_h2_invariance.py.

h2_W <- rep(c(1, 1.25, 1.5, 1.75), 3)
h2_base <- list(
  a = c(1.2, 0.9, 1.4, 1.1, 1.0, 1.3, 0.8, 1.2, 1.1, 1.5, 0.9, 1.0),
  b = c(1.1, 1.0, 1.5, 1.0, 1.2, 1.2, 0.9, 1.3, 1.0, 1.4, 1.0, 1.1),  # close to a: k* > 0, stability < 1
  c = c(1.6, 1.4, 1.5, 1.3, 1.8, 1.2, 1.6, 1.4, 1.5, 1.9, 1.3, 1.6)
)
h2_variants <- list(one_decimal = h2_base, `times_1e-20` = lapply(h2_base, function(v) v * 1e-20))

h2_outputs <- function(L, w, drop_churn) {
  calls <- list(
    pooled_winner = function() pooled_winner(L, w),
    decision_breakdown = function() decision_breakdown(L, w, return_ties = TRUE),
    breakdown_number = function() breakdown_number(L$a, L$b, w),
    winner_stability = function() winner_stability(L, w, n_boot = 50),
    fragility = function() fragility(L, w, n_boot = 50),
    concentration_share = function() concentration_share(L, w),
    pivot_agreement = function() pivot_agreement(L, w, n_boot = 50),
    minimum_detectable_edge = function() minimum_detectable_edge(L, w),
    significance_boundary = function() significance_boundary(L, w),
    mcb_bound = function() mcb_bound(L, w),
    resolution_report = function() resolution_report(L, w),
    selection_regret = function() selection_regret(L, w),
    report = function() report(loss_panel(L, weights = w)),
    compare = function() compare(loss_panel(L, weights = w), loss_panel(L, weights = w), n_perm = 50)
  )
  lapply(stats::setNames(names(calls), names(calls)), function(name) {
    warns <- character(0)
    value <- withCallingHandlers(
      tryCatch(calls[[name]](), error = function(e) list(error = conditionMessage(e))),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (name == "compare" && drop_churn) value$churn_base_rate <- NULL
    list(value = value, warnings = sort(warns))
  })
}

test_that("scaling w by a power of two changes nothing", {
  p2 <- selectionfragility:::.p2
  for (variant in names(h2_variants)) {
    L <- h2_variants[[variant]]
    for (k in c(-1060L, -520L, 300L)) {
      scaled <- h2_W * p2(k)
      back <- (scaled * p2((-k) %/% 2L)) * p2(-k - (-k) %/% 2L)
      expect_identical(back, h2_W)  # every w * 2^k is exact (undone in two steps: 2^1060 overflows)
      base <- h2_outputs(L, h2_W, drop_churn = k == -1060L)
      other <- h2_outputs(L, scaled, drop_churn = k == -1060L)
      for (name in names(base)) {
        expect_identical(other[[name]], base[[name]], info = paste(variant, k, name))
      }
    }
  }
})

test_that("subnormal weights still find a breakdown", {
  L <- h2_variants[["times_1e-20"]]
  w <- h2_W * selectionfragility:::.p2(-1060L)
  expect_gt(decision_breakdown(L, w)$k, 0L)
  expect_lt(winner_stability(L, w, n_boot = 50)$stability, 1)
})

test_that("report() on 1e-310 weights names the k* and the largest contributor", {
  la <- rep(1e-20, 8)
  lb <- la + c(1, 2, 1, 1, 9, 1, 1, 1) * 1e-21
  text <- suppressWarnings(report(loss_panel(list(a = la, b = lb), weights = rep(1e-310, 8))))
  expect_true(grepl("k*=8 of 8 periods", text, fixed = TRUE))
  expect_true(grepl("largest single contributor: 4", text, fixed = TRUE))
})

test_that("the 1e-100 refusal and its constant are gone from the namespace", {
  ns <- asNamespace("selectionfragility")
  expect_false(exists(".MIN_LARGEST_WEIGHT", envir = ns, inherits = FALSE))
  expect_false(exists(".fsum", envir = ns, inherits = FALSE))
})
