# E21 (parity/PARITY.md section 8.4): uniform loss and weight magnitude caps, one weight helper,
# one loss-magnitude helper, and a scale-free uniformity test. (The tiny-weight refusal E21 added where
# n_eff is computed is gone since 3b: weights are scaled to [1, 2) first, H2.) The Python twin is tests/test_e21_magnitude_caps.py: same cases and messages,
# except where a language has no equivalent input. Python only: from_forecasts (R has none; G1),
# integers beyond float range, and the 1-D shape rule (R reads a matrix as a vector; E6). R only:
# logical and factor weights (Python accepts booleans until E6), list-weight coercion, and the
# uniformity helper's NA guard. The compare() clamp test cannot fail in R today (R's mean() of equal
# weights is exact); it pins the shared rule.

loss_msg <- function(where) {
  paste0("loss values must not exceed 1e+100 in magnitude (", where, "); a value this large is almost certainly")
}
weight_cap <- "weights must not exceed 1e+100 in magnitude; only relative weights matter, so rescale them."

T <- 12
A <- c(1.0, 1.3, 1.1, 1.6, 1.2, 1.4, 1.05, 1.5, 1.25, 1.35, 1.15, 1.45)
CLEAR <- list(a = A, b = A + c(0.5, 0.7, 0.4, 0.9, 0.6, 0.8, 0.45, 0.75, 0.55, 0.65, 0.5, 0.7))
BIG <- list(a = c(1, 2, 1e101, rep(1, T - 3)), b = rep(2, T))

test_that("the loss cap applies at every entry point, with one message", {
  calls <- list(
    function() pooled_winner(BIG), function() decision_breakdown(BIG),
    function() fragility(BIG, n_boot = 5), function() surprise_concentration(BIG),
    function() mcb_bound(BIG), function() resolution_report(BIG), function() loss_panel(BIG)
  )
  for (f in calls) expect_error(f(), loss_msg("model 'a'"), fixed = TRUE)
})

test_that("breakdown_number() and mcs() name their own source", {
  ok <- rep(2, T); w <- rep(1, T)
  expect_error(breakdown_number(BIG$a, ok, w), loss_msg("la"), fixed = TRUE)
  expect_error(breakdown_number(ok, BIG$a, w), loss_msg("lb"), fixed = TRUE)
  expect_error(mcs(cbind(BIG$a, ok)), loss_msg("the loss matrix"), fixed = TRUE)
})

test_that("a loss of exactly 1e100 is allowed", {
  # 0x1.249ad2594c37dp+332 is the correctly rounded 1e100; R's parser reads the literal `1e100` one
  # ulp higher, which is past the cap (as it is in Python), so the boundary is written in hex.
  L <- list(a = c(0x1.249ad2594c37dp+332, rep(1, T - 1)), b = rep(2, T))
  expect_identical(pooled_winner(L), "b")
})

test_that("the weight cap applies on raw paths and panels", {
  w <- rep(1, T); w[4] <- 2e100
  expect_error(pooled_winner(CLEAR, w), weight_cap, fixed = TRUE)
  expect_error(decision_breakdown(CLEAR, w), weight_cap, fixed = TRUE)
  expect_error(breakdown_number(CLEAR$a, CLEAR$b, w), weight_cap, fixed = TRUE)
  expect_error(loss_panel(CLEAR, weights = w), weight_cap, fixed = TRUE)
})

test_that("tiny weights give the unit-weight answer", {
  # Since 3b (H2, parity/PARITY.md 8.7.2) the 1e-100 refusal is gone: weights are scaled to [1, 2) first,
  # so the call equals the same call with w * 2^k exactly, and the unit-weight call within 1e-12.
  w <- rep(1e-200, T)
  expect_identical(pooled_winner(CLEAR, w), "a")
  expect_silent(loss_panel(CLEAR, weights = w))
  out <- resolution_report(CLEAR, w)
  exact <- resolution_report(CLEAR, w * .p2(600))
  unit <- resolution_report(CLEAR, rep(1, T))
  expect_identical(out$mde, exact$mde)
  expect_identical(out$observed_edge, exact$observed_edge)
  expect_equal(out$mde, unit$mde, tolerance = 1e-12)
  expect_equal(out$observed_edge, unit$observed_edge, tolerance = 1e-12)
})

test_that("discounted weights with a tiny tail are accepted", {
  n <- 2200
  set.seed(1)
  L <- list(a = rnorm(n, 1.0, 0.1), b = rnorm(n, 1.2, 0.1))
  w <- 0.9^(n - 1 - (0:(n - 1)))
  expect_true(min(w) < 1e-100 && max(w) >= 1e-100)
  expect_true(is.finite(resolution_report(L, w)$mde))
})

test_that("the uniformity test is scale-free", {
  u <- selectionfragility:::.weights_are_uniform
  expect_false(u(c(1e-9, 5e-9)))
  expect_true(u(c(1e-9, 1e-9, 1e-9)))
  expect_true(u(c(7, 7)))
  expect_true(u(c(0, 0)))
})

test_that("MCS weights go through the weight helper", {
  expect_error(identified(CLEAR, w = rep(-1, T)), "must not contain negative values", fixed = TRUE)
  expect_error(identified(CLEAR, w = c(rep(1, T - 1), 3)), "non-uniform period weights", fixed = TRUE)
})

test_that("breakdown_number() checks in the specified order", {
  la <- rep(1, T); lb <- rep(2, T)
  expect_error(breakdown_number(la, lb, "abc"), "must all have the same length", fixed = TRUE)
  nan_la <- la; nan_la[1] <- NaN
  big_lb <- lb; big_lb[2] <- 1e101
  expect_error(breakdown_number(nan_la, big_lb, rep(1, T)), "requires finite", fixed = TRUE)
})

test_that("the thresholds are the exact doubles both languages use", {
  # 1e100 and 1e-100 as correctly rounded doubles, and one ulp past them; written in hex because R's
  # decimal parser reads `1e100` one ulp high and `1e-100` two ulps low (E21 review).
  cap <- 0x1.249ad2594c37dp+332; up <- 0x1.249ad2594c37ep+332
  tiny_ <- 0x1.bff2ee48e053p-333; lo <- 0x1.bff2ee48e052fp-333  # 1e-100 and one ulp below
  w_ok <- rep(1, T); w_ok[1] <- cap
  w_up <- rep(1, T); w_up[1] <- up
  expect_true(pooled_winner(CLEAR, w_ok) %in% names(CLEAR))
  expect_error(pooled_winner(CLEAR, w_up), weight_cap, fixed = TRUE)
  expect_error(pooled_winner(list(a = c(up, rep(1, T - 1)), b = rep(2, T))), loss_msg("model 'a'"), fixed = TRUE)
  # No lower bound since 3b (H2): the same call with w * 2^k exactly, one ulp lower within 1e-12.
  at_tiny <- mcb_bound(CLEAR, rep(tiny_, T))
  expect_identical(at_tiny, mcb_bound(CLEAR, rep(tiny_, T) * .p2(300)))
  expect_equal(mcb_bound(CLEAR, rep(lo, T)), at_tiny, tolerance = 1e-12)
})

# --- E21 review: rules no earlier test pinned down; each kills a mutant that survived.

test_that("a negative loss beyond the cap is refused", {
  expect_error(pooled_winner(list(a = c(-1e101, A[-1]), b = CLEAR$b)), loss_msg("model 'a'"), fixed = TRUE)
})

test_that("the MCS paths cap losses and weights", {
  expect_error(identified(list(a = c(1e101, A[-1]), b = CLEAR$b)), loss_msg("model 'a'"), fixed = TRUE)
  expect_error(mcs_size(CLEAR, w = rep(2e100, T)), weight_cap, fixed = TRUE)
})

test_that("MCS weights are checked against the panel length", {
  expect_error(identified(CLEAR, w = c(1, 1)), "weights must have length 12 (one per period); got length 2.", fixed = TRUE)
})

test_that("the MCS weight check comes after the reps check", {
  expect_error(mcs_size(CLEAR, w = rep(NaN, T), reps = -1), "reps must be", fixed = TRUE)
})

test_that("weight length is checked on raw paths", {
  expect_error(pooled_winner(CLEAR, rep(1, T - 1)), "weights must have length 12 (one per period); got length 11.", fixed = TRUE)
})

test_that("negative weights are checked before the cap", {
  expect_error(pooled_winner(CLEAR, c(-1, 2e100, rep(1, T - 2))), "must not contain negative values", fixed = TRUE)
})

test_that("breakdown_number() checks weights before finiteness", {
  expect_error(breakdown_number(c(NaN, A[-1]), CLEAR$b, c(2e100, rep(1, T - 1))), weight_cap, fixed = TRUE)
})

test_that("breakdown_number() validates weights before coercing them", {
  expect_error(breakdown_number(CLEAR$a, CLEAR$b, rep(TRUE, T)), "not logical (TRUE/FALSE)", fixed = TRUE)
  expect_error(breakdown_number(CLEAR$a, CLEAR$b, factor(rep(1, T))), "not a factor", fixed = TRUE)
})

test_that("weights of 1e-60 give the unit-weight mde (no tiny-weight floor since 3b)", {
  # suppressWarnings: R's small-sample MCS warning (a known D-section difference; Python has none yet)
  expect_equal(suppressWarnings(resolution_report(CLEAR, rep(1e-60, T)))$mde, 0.09133935048897007, tolerance = 1e-12)
})

test_that("a list of weights that cannot be converted is reported as such", {
  expect_error(pooled_winner(CLEAR, c(as.list(rep(1, T - 1)), list("x"))),
               "got values that could not be converted to numeric.", fixed = TRUE)
})

test_that("the uniformity test returns FALSE on an NA weight", {
  expect_false(selectionfragility:::.weights_are_uniform(c(1, NA)))
})

test_that("compare() accepts weights at the cap", {
  # compare()'s churn base rate adds a period weighted by mean(w). Python's np.mean of ten 1e100s is one
  # ulp above the cap; both languages clamp the mean to max(w). Weights at the cap must give exactly what
  # unit weights give: only relative weights matter.
  a <- c(0.05, 0.75, 0.45, 0.15, 0.85, 0.55, 0.25, 0.95, 0.65, 0.35)
  b <- c(-0.24, 1.05, 0.16, 0.45, 0.56, 0.85, -0.04, 1.25, 0.36, 0.65)
  cap <- 0x1.249ad2594c37dp+332
  P <- loss_panel(list(a = a, b = b), weights = rep(cap, 10))
  Q <- loss_panel(list(a = a, b = b))
  rp <- suppressWarnings(compare(P, P))$churn_base_rate
  rq <- suppressWarnings(compare(Q, Q))$churn_base_rate
  expect_identical(rp, rq)
  expect_gt(rq, 0)
})

test_that(".effective_n() keeps its own cap", {
  # Not reachable through the public functions; pinned so its message cannot drift from the helper's.
  expect_error(selectionfragility:::.effective_n(c(2e100, rep(1, T - 1))), weight_cap, fixed = TRUE)
})

test_that("the uniformity of no weights is TRUE, without a warning", {
  expect_no_warning(expect_true(selectionfragility:::.weights_are_uniform(numeric(0))))
})

# --- 2026-11-20 audit: rules a fresh mutation pass could break without any test noticing.

test_that("an infinite loss gets the non-finite message, not the magnitude one", {
  # section 8.4: the magnitude check runs AFTER the finiteness check
  for (x in c(Inf, -Inf)) {
    bad <- c(x, A[-1])
    expect_error(pooled_winner(list(a = bad, b = CLEAR$b)), "non-finite loss values", fixed = TRUE)
    expect_error(decision_breakdown(list(a = bad, b = CLEAR$b)), "non-finite loss values", fixed = TRUE)
    expect_error(mcs(cbind(bad, CLEAR$b)), "non-finite values", fixed = TRUE)
    expect_error(breakdown_number(bad, CLEAR$b, rep(1, T)), "requires finite", fixed = TRUE)
  }
})

test_that("breakdown_number() checks la before lb", {
  expect_error(breakdown_number(c(1e101, A[-1]), c(2e101, CLEAR$b[-1]), rep(1, T)), loss_msg("la"), fixed = TRUE)
})

test_that("the uniformity tolerance is pinned", {
  # Exact doubles as hex (R's decimal parser can be an ulp off, and these sit on the tolerance boundary).
  # Each vector separates the rule from a plausible wrong variant; the Python twin has the same vectors.
  u <- selectionfragility:::.weights_are_uniform
  expect_false(u(c(0x1.0000000000000p+0, 0x1.000053e2d6239p+0, 0x1.0000b81cf89a7p+0)))   # [1.0, 1.000005, 1.000010974]
  expect_true(u(c(0x1.0000000000000p+0, 0x1.000053e2d6239p+0, 0x1.0000a7f09f64ep+0)))   # [1.0, 1.000005, 1.00001001]
  expect_false(u(c(0x1.fffe4bcad9ad8p-1, 0x1.000027981f711p+0, 0x1.ffffe7d73f419p-1, 0x1.ffff273d05c4ep-1)))   # [0.999987, 1.00000236, 0.99999928, 0.99999354]
  expect_true(u(c(0x1.00001d313e3b8p+0, 0x1.000033569994cp+0, 0x1.fffeea813dad3p-1)))   # [1.00000174, 1.00000306, 0.99999173]
  expect_false(u(c(0x1.0000000000000p+0, 0x1.000346dc5d639p+0)))   # [1.0, 1.00005]
  expect_true(u(c(0x1.0000000000000p+0, 0x1.000096feb4a66p+0)))   # [1.0, 1.000009]
})

test_that("a weight vector mostly far below 1e-100 still gives a finite mde", {
  w <- c(rep(2e-100, 4), rep(1e-300, T - 4))
  expect_true(mean(w) < 1e-100 && max(w) >= 1e-100)
  mde <- suppressWarnings(resolution_report(CLEAR, w))$mde
  expect_true(is.finite(mde) && mde > 0)
})

test_that("an unconvertible list of weights is reported as such before its length, without a warning", {
  w <- c(as.list(rep(1, T - 2)), list("x"))             # wrong length AND unconvertible: type comes first
  expect_no_warning(expect_error(pooled_winner(CLEAR, w), "could not be converted to numeric", fixed = TRUE))
})

test_that("model names are quoted plainly in the loss message", {
  expect_error(loss_panel(list("o'k" = c(1e101, A[-1]), b = CLEAR$b)), loss_msg("model 'o'k'"), fixed = TRUE)
})
