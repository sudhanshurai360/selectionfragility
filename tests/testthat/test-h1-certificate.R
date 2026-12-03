# H1 (parity/PARITY.md section 8.6): the Prop 2.2 certificate is computed on the equal-weights decision.
# Pinned panels P1-P7 and their measured values are in 8.6; the Python twin is tests/test_h1_certificate.py
# (same panels, same texts). Weights are exact hex: 0x1.000010c6f7a0bp+0 = 1+1e-6, 0x1.ffffde7210be9p-1 = 1-1e-6.

cert_text <- selectionfragility:::.prop22_certificate_text
CERT <- "certifies non-significance at the 5% level (Prop. 2.2, no simulation)"
NOCERT <- "does not certify non-significance at the 5% level"
NOCON <- "no constraint from Proposition 2.2 at this k*"
disp <- function(L) stats::setNames(names(L), names(L))

P1 <- list(L = list(a = c(4, 4, 3, 2, 3, 1, 1, 2, 4, 3, 2, 2), b = c(2, 2, 4, 0, 1, 2, 3, 2, 1, 0, 1, 0), c = c(3, 2, 1, 2, 2, 2, 2, 3, 0, 0, 3, 4)), w = c(1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1))
P2 <- list(L = list(a = c(3, 1, 4, 2, 1, 2, 4, 2, 0, 1, 4, 2), b = c(1, 4, 1, 1, 0, 4, 4, 1, 2, 1, 4, 4), c = c(0, 1, 4, 1, 1, 4, 1, 4, 3, 0, 0, 0)), w = c(0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1))
P3 <- list(L = list(a = c(2, 3, 3, 0, 4, 4, 4, 1, 2, 2), b = c(0, 1, 0, 0, 2, 1, 0, 4, 0, 1), c = c(1, 2, 4, 0, 0, 1, 0, 0, 4, 1)), w = c(0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1))
P4 <- list(L = list(a = c(3, 3, 0, 4, 4, 4, 4, 3), b = c(1, 4, 1, 2, 3, 3, 1, 2), c = c(2, 1, 1, 4, 1, 2, 0, 3)), w = c(0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1))
P5 <- list(L = list(a = c(4, 4, 3, 3, 0, 3, 2, 0), b = c(1, 2, 3, 2, 3, 4, 3, 1)), w = c(1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0))
P6 <- list(L = list(a = c(4, 2, 3, 1, 4, 3, 4, 0, 0, 0, 2, 2), b = c(2, 0, 0, 2, 0, 2, 0, 1, 0, 1, 2, 2)), w = c(0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0))
P7 <- list(L = list(a = rep(0, 6), b = rep(1, 6)), w = rep(1, 6))
WEIGHTED <- list(P1 = list("b", 3L, "c"), P2 = list("c", 3L, "a"), P3 = list("b", 2L, "c"), P4 = list("c", 2L, "b"),
                 P5 = list("a", 1L, "b"), P6 = list("b", 5L, "a"))
EQUAL <- list(P1 = list(2L, "c"), P2 = list(2L, "a"), P3 = list(1L, "c"), P4 = list(1L, "b"), P6 = list(4L, "a"))
PANELS <- list(P1 = P1, P2 = P2, P3 = P3, P4 = P4, P5 = P5, P6 = P6)

test_that("branch 1: non-uniform weights", {
  expect_identical(cert_text(P3$L, c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10), "b", 1L, "c", 10L, disp(P3$L)),
                   list(text = "no constraint from Proposition 2.2 (panel has non-uniform weights)", certificate = NA))
})

test_that("branch 3: equal-weights k* = 0", {
  expect_identical(cert_text(P5$L, P5$w, "a", 1L, "b", 8L, disp(P5$L)),
                   list(text = "no constraint from Proposition 2.2 (with equal weights, a does not lead b: k*=0)",
                        certificate = NA))
})

test_that("branch 4: TRUE when the printed decision is the equal-weights one", {
  for (n in c("P1", "P2", "P3", "P4")) {
    p <- PANELS[[n]]
    expect_identical(cert_text(p$L, p$w, WEIGHTED[[n]][[1]], EQUAL[[n]][[1]], EQUAL[[n]][[2]], length(p$w), disp(p$L)),
                     list(text = CERT, certificate = TRUE))
  }
})

test_that("branch 4: FALSE and NA", {
  expect_identical(cert_text(P6$L, P6$w, "b", 4L, "a", 12L, disp(P6$L)), list(text = NOCERT, certificate = FALSE))
  expect_identical(cert_text(P7$L, P7$w, "a", 6L, "b", 6L, disp(P7$L)), list(text = NOCON, certificate = NA))
})

test_that("branch 5: names the equal-weights decision", {
  for (n in c("P1", "P2", "P3", "P4")) {
    p <- PANELS[[n]]; wt <- WEIGHTED[[n]]; eq <- EQUAL[[n]]
    expect_identical(cert_text(p$L, p$w, wt[[1]], wt[[2]], wt[[3]], length(p$w), disp(p$L)),
                     list(text = sprintf("for the equal-weights statistic, %s vs %s has k*=%d: %s", wt[[1]], eq[[2]], eq[[1]], CERT),
                          certificate = TRUE))
  }
})

test_that("branch 5: FALSE text", {
  expect_identical(cert_text(P6$L, P6$w, "b", 5L, "a", 12L, disp(P6$L)),
                   list(text = paste0("for the equal-weights statistic, b vs a has k*=4: ", NOCERT), certificate = FALSE))
})

test_that("contract 1: weights that pass the test are replaced by equal weights", {
  for (p in PANELS) expect_identical(certified_tied_subset(p$L, p$w), certified_tied_subset(p$L))
})

test_that("contract 2: the certificate matches subset membership", {
  for (n in c("P1", "P2", "P3", "P4", "P6")) {
    p <- PANELS[[n]]; wt <- WEIGHTED[[n]]
    cert <- cert_text(p$L, p$w, wt[[1]], wt[[2]], wt[[3]], length(p$w), disp(p$L))$certificate
    expect_identical(isTRUE(cert), EQUAL[[n]][[2]] %in% certified_tied_subset(p$L))
  }
})

test_that("the subset changes where 8.6 says", {
  expect_identical(certified_tied_subset(P1$L, P1$w), c("b", "c"))
  expect_identical(certified_tied_subset(P2$L, P2$w), c("a", "b", "c"))
})

test_that("non-uniform weights are still refused", {
  expect_error(certified_tied_subset(P3$L, c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)), "only supports uniform weights", fixed = TRUE)
})

# Added after the H1 confirmation review (2026-11-20): values measured identical in Python and R.
P8 <- list(L = list(a = c(4, 1, 0, 3, 5, 2, 3), b = c(4, 1, 1, 4, 5, 2, 4), c = c(3, 1, 2, 3, 6, 2, 5)),
           w = c(0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0,
                 0x1.ffffde7210be9p-1))

test_that("report() prints the equal-weights certificate", {
  # report() must use the helper: weighted k*=3 vs b, equal-weights k*=2 vs c (the old code printed a bare
  # certificate attached to the weighted k*).
  out <- suppressWarnings(report(loss_panel(P8$L, weights = P8$w)))
  x <- strsplit(paste(out, collapse = "\n"), "\n")[[1]]
  expect_true(paste0("  k*=3 of 7 periods (2, 3, 6) -- for the equal-weights statistic, a vs c has k*=2: ", CERT) %in% x)
})

test_that("branch 4 needs the same rival too", {
  L <- list(a = c(0, 0, 1, 0), b = c(1, 1, 1, 1), c = c(1, 1, 1, 1))
  expect_identical(cert_text(L, NULL, "a", 3L, "c", 4L, disp(L)),
                   list(text = paste0("for the equal-weights statistic, a vs b has k*=3: ", NOCERT), certificate = FALSE))
  expect_identical(cert_text(L, NULL, "a", 3L, "b", 4L, disp(L)), list(text = NOCERT, certificate = FALSE))
})

test_that("display names are used", {
  expect_identical(cert_text(P8$L, P8$w, "a", 3L, "b", 7L, c(a = "A!", b = "b ", c = "C")),
                   list(text = paste0("for the equal-weights statistic, A! vs C has k*=2: ", CERT), certificate = TRUE))
})

test_that("exactly uniform subnormal weights use equal weights", {
  # before H1 these weights reached the weighted computation and admitted b
  L <- list(a = rep(1e-20, 10), b = rep(3e-20, 10))
  expect_identical(certified_tied_subset(L, w = rep(1e-310, 10)), "a")
  expect_identical(certified_tied_subset(L), "a")
})

# Added after the second confirmation review (2026-11-20): values measured identical in Python and R.
test_that("the champion is chosen with equal weights too", {
  # a and b have equal sums; the weights pick b, equal weights pick a. Old code gave c("a", "b").
  L <- list(a = c(0, 3, 1, 0, 3, 4, 1, 1), b = c(3, 1, 4, 1, 1, 3, 0, 0), c = c(4, 3, 4, 2, 2, 1, 0, 3))
  w <- c(0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0, 0x1.ffffde7210be9p-1, 1, 0x1.000010c6f7a0bp+0,
         0x1.ffffde7210be9p-1, 1)
  expect_identical(c(pooled_winner(L, w), pooled_winner(L)), c("b", "a"))
  expect_identical(certified_tied_subset(L, w), c("a", "b", "c"))
  expect_identical(certified_tied_subset(L), c("a", "b", "c"))
})

test_that("branch 3 uses the printed champion and display names", {
  # P5 with the names swapped: the weighted champion b does not lead a with equal weights
  L <- list(b = c(4, 4, 3, 3, 0, 3, 2, 0), a = c(1, 2, 3, 2, 3, 4, 3, 1))
  expect_identical(pooled_winner(L, P5$w), "b")
  expect_identical(cert_text(L, P5$w, "b", 1L, "a", 8L, c(a = "A1", b = "B1")),
                   list(text = "no constraint from Proposition 2.2 (with equal weights, B1 does not lead A1: k*=0)",
                        certificate = NA))
})
