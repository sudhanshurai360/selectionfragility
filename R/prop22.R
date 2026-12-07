# prop22.R — Proposition 2.2, inverted into a k* certificate, plus the certified-tied subset.
# Port of prop22.py.

#' @keywords internal
.prop22_threshold <- function(T, z = 1.96) {
  k <- 0
  while ((k + 1) < T && sqrt(T * (k + 1) / (T - (k + 1))) < z) k <- k + 1
  k
}

#' Zero-simulation certificate of non-significance for a champion-vs-rival k*
#'
#' Two preconditions this function cannot check from a bare `k`/`T`: (1) `k` must come from an
#' unweighted [breakdown_number()] call -- on a weighted k* the certificate is unsound; (2) it
#' certifies the single binding rival named by k*'s definition, not one found by re-running
#' [decision_breakdown()] until a favorable rival turns up (for that multiple-comparisons case,
#' use [mcb_bound()], which Bonferroni-corrects).
#'
#' Known limitation (H15): k* treats a margin below about 1e-12 of the loss level as a tie, so when
#' per-period loss differences are that small relative to the losses themselves, a consistent lead can get
#' a small k* (or k* = 0, when the whole margin is below that tolerance, including when the pooled
#' winner's own tie rule names the other model) and a false certificate; check the raw differences in that
#' regime. A fix is planned.
#'
#' @param k The pairwise decision breakdown point (k*).
#' @param T Number of periods.
#' @param z Two-sided critical value (default 1.96, two-sided 5%).
#' @return `TRUE`/`FALSE`, or `NA` when the certificate does not apply (`k <= 0` or `k >= T`) --
#'   see `?selectionfragility`'s "Sentinel conventions" section for why this is `NA`, not `NULL`.
#' @seealso [certified_tied_subset()] (applies this certificate across a whole panel),
#'   [breakdown_number()]/[decision_breakdown()] (where `k` comes from), [mcb_bound()] (the
#'   multiple-comparisons-corrected analogue for an adaptively-searched rival).
#' @export
#' @examples
#' prop22_certifies(2, T = 10)   # TRUE  -- k*=2 is certified non-significant at T=10
#' prop22_certifies(5, T = 10)   # FALSE -- k*=5 is too large for Prop 2.2 to certify
#' prop22_certifies(0, T = 10)   # NA -- sentinel: k <= 0 means no breakdown exists, out of scope
#' prop22_certifies(10, T = 10)  # NA -- sentinel: k >= T is also out of scope
prop22_certifies <- function(k, T, z = 1.96) {
  if (!(length(k) == 1 && length(T) == 1 && length(z) == 1)) {
    stop(sprintf(
      "prop22_certifies() requires k, T, z to each be a single value -- got length(k)=%d, length(T)=%d, length(z)=%d.",
      length(k), length(T), length(z)
    ), call. = FALSE)
  }
  if (!(is.finite(k) && is.finite(T) && is.finite(z))) {
    stop(sprintf("prop22_certifies() requires finite k, T, z -- got k=%s, T=%s, z=%s", k, T, z), call. = FALSE)
  }
  if (z <= 0) stop(sprintf("prop22_certifies() requires z > 0 (a critical value) -- got z=%s", z), call. = FALSE)
  .require_whole(k, "prop22_certifies(): k")
  .require_whole(T, "prop22_certifies(): T")
  if (k <= 0 || k >= T) return(NA)
  isTRUE(k <= .prop22_threshold(T, z = z))
}

#' @keywords internal
# Same tolerance as numpy's np.allclose(u, u[0]) (atol=1e-8, rtol=1e-5) on u = w / max|w|, so R and
# Python agree on which weight vectors count as uniform.
.weights_are_uniform <- function(w) {
  # E21 (parity/PARITY.md section 8.4): scale-free -- the test runs on w / max|w|, so uniformity does
  # not depend on the weights' overall scale (an absolute tolerance of 1e-8 called c(1e-9, 5e-9)
  # uniform). Same rule as Python's np.allclose(u, u[0]). An all-zero vector counts as uniform.
  w <- as.numeric(w)
  if (length(w) == 0) return(TRUE)     # same answer as Python, without max()'s empty-input warning
  m <- max(abs(w))
  if (is.na(m)) return(FALSE)          # an NA weight: not uniform (as Python's allclose returns False)
  if (m == 0) return(TRUE)
  u <- w / m
  isTRUE(all(abs(u - u[1]) <= 1e-8 + 1e-5 * abs(u[1])))
}

#' No-bootstrap lower bound on the tied set's size
#'
#' The champion plus every rival whose pairwise k* is certified non-significant by Proposition 2.2.
#' A no-bootstrap lower bound on the tied set's size -- NOT a confidence set, and NOT nested in the
#' Model Confidence Set: the two use different criteria (an i.i.d. population-sd certificate here
#' vs. the MCS's block bootstrap), so on a real panel this subset can diverge from the MCS in either
#' direction. Use it as a lower bound, never as an alternative MCS.
#'
#' Known limitation (H15): k* treats a margin below about 1e-12 of the loss level as a tie, so when
#' per-period loss differences are that small relative to the losses themselves, a consistent lead can get
#' a small k* (or k* = 0, when the whole margin is below that tolerance, including when the pooled
#' winner's own tie rule names the other model) and a false certificate; check the raw differences in that
#' regime. A fix is planned.
#'
#' @param L A named list `{model: vector}` or a `loss_panel`.
#' @param w Optional numeric vector of per-period weights. Non-uniform weights are refused; weights
#'   that pass the uniformity test are replaced by equal weights, because Proposition 2.2 is proved for
#'   the unweighted k* (see the package's R/Python parity contract notes).
#' @param z Two-sided critical value (default 1.96, two-sided 5%).
#' @return A sorted character vector of model names in the certified tied subset.
#' @seealso [prop22_certifies()] (the underlying per-k* certificate), [mcs()]/[identified()]
#'   (bootstrap-based tie assessment, no uniform-weight restriction).
#' @export
#' @examples
#' # ar1 and nbeats are a genuine near-tie; ets is clearly worse.
#' L <- list(
#'   ar1    = c(1.00, 0.98, 1.02, 1.01, 0.99, 1.03, 0.97, 1.00, 1.02, 0.98),
#'   nbeats = c(1.01, 0.97, 1.03, 1.00, 0.98, 1.04, 0.96, 1.01, 1.01, 0.99),
#'   ets    = c(1.20, 1.18, 1.22, 1.21, 1.19, 1.23, 1.17, 1.20, 1.22, 1.18)
#' )
#' panel <- loss_panel(L)
#' certified_tied_subset(panel)  # c("ar1", "nbeats") -- ets is not certified tied
certified_tied_subset <- function(L, w = NULL, z = 1.96) {
  up <- .unwrap_panel(L, w); L <- up$L; w <- up$w
  L <- .as_loss_dict(L)
  T <- .validate_losses(L, w)
  w <- if (is.null(w)) rep(1, T) else as.numeric(w)
  if (!.weights_are_uniform(w)) {
    stop(paste0(
      "certified_tied_subset() only supports uniform weights (or w=NULL) -- Proposition 2.2's ",
      "bound is proved for the unweighted i.i.d. population-sd statistic, and applying it to a ",
      "WEIGHTED breakdown point is unsound. No MCS engine in this package (mcs()/",
      "model_confidence_set(), or the independent mcs_size()/identified()) supports genuinely ",
      "non-uniform weighting either. For a weighted panel, use winner_stability() or fragility(), ",
      "which do accept arbitrary weights."
    ), call. = FALSE)
  }
  w <- rep(1, T)              # H1: the certificate is about the unweighted k* (8.6)
  Lf <- lapply(L, as.numeric)
  champ <- .pooled_winner_core(Lf, w)
  la <- Lf[[champ]]
  subset <- champ
  for (m in sort(setdiff(names(L), champ), method = "radix")) {
    res <- .breakdown_number_core(la, Lf[[m]], w)  # loops call cores (parity/PARITY.md 8.7.4)
    k <- res$k
    cert <- prop22_certifies(k, T, z = z)
    if (k == 0 || isTRUE(cert)) subset <- c(subset, m)
  }
  sort(unique(subset), method = "radix")
}
