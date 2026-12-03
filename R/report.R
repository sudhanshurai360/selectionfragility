# report.R — the one-screen report. Port of report.py; returns a single formatted string.

# Date/time labels print at the panel's cadence: "%Y-%m" when every label is the same day of month
# at midnight (monthly or coarser, as in Python), otherwise the full date, plus time if any.
#' @keywords internal
.label_format <- function(labels) {
  if (!(inherits(labels, "Date") || inherits(labels, "POSIXt"))) return(NULL)
  has_time <- inherits(labels, "POSIXt") && any(format(labels, "%H:%M:%S") != "00:00:00")
  if (has_time) return("%Y-%m-%d %H:%M")
  if (length(unique(format(labels, "%d"))) <= 1) "%Y-%m" else "%Y-%m-%d"
}

#' @keywords internal
.fmt_label <- function(lbl, fmt = "%Y-%m") {
  if (inherits(lbl, "Date") || inherits(lbl, "POSIXt")) {
    tryCatch(format(lbl, fmt), error = function(e) as.character(lbl))
  } else {
    as.character(lbl)
  }
}

#' @keywords internal
.disambiguate_labels <- function(labels_subset, fmt = "%Y-%m") {
  base <- vapply(labels_subset, .fmt_label, character(1), fmt = fmt)
  if (length(unique(base)) == length(base)) return(base)
  finer_fmt <- if (inherits(labels_subset, "POSIXt")) "%Y-%m-%d %H:%M:%S" else "%Y-%m-%d"
  finer <- vapply(seq_along(labels_subset), function(i) {
    lbl <- labels_subset[[i]]
    if (inherits(lbl, "Date") || inherits(lbl, "POSIXt")) {
      out <- tryCatch(format(lbl, finer_fmt), error = function(e) NA_character_)
      if (!is.na(out)) return(out)
    }
    base[i]
  }, character(1))
  if (length(unique(finer)) == length(finer)) return(finer)
  counts <- table(finer)
  out <- character(length(finer))
  seen_map <- list()
  for (i in seq_along(finer)) {
    txt <- finer[i]
    seen_map[[txt]] <- (seen_map[[txt]] %||% 0L) + 1L
    out[i] <- if (counts[[txt]] == 1) txt else sprintf("%s (#%d)", txt, seen_map[[txt]])
  }
  out
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Shared escaping for printed model names and period labels, so a name containing a newline or
# ANSI escape cannot inject fake lines into the report.
#' @keywords internal
.has_control_char <- function(x) grepl("[\\x00-\\x1f\\x7f]", x, perl = TRUE)

#' @keywords internal
.escape_control_chars <- function(x) {
  ifelse(.has_control_char(x), encodeString(x, quote = "'"), x)
}

#' @keywords internal
.fmt_pct <- function(x) {
  if (is.null(x) || is.na(x) || !is.finite(x)) return("n/a")
  sprintf("%.1f%%", x * 100)
}

#' @keywords internal
.strict_win_counts <- function(L) {
  models <- sort(names(L), method = "radix")
  M <- do.call(rbind, lapply(models, function(m) as.numeric(L[[m]])))
  pmin <- apply(M, 2, min)
  is_min <- sweep(M, 2, pmin, `==`)
  n_min <- colSums(is_min)
  unique_min <- is_min & matrix(n_min == 1, nrow = nrow(M), ncol = ncol(M), byrow = TRUE)
  wins <- rowSums(unique_min)
  stats::setNames(as.integer(wins), models)
}

#' @keywords internal
# The PIVOT certificate line (H1, parity/PARITY.md section 8.6). `k, opp` are the printed weighted
# decision_breakdown(L, w, a = champ) result and `disp` the report's name display mapping. Returns
# list(text, certificate) with certificate TRUE/FALSE/NA. Python's twin is report.py's
# _prop22_certificate_text; the texts are identical in both languages.
.prop22_certificate_text <- function(L, w, champ, k, opp, T, disp) {
  if (!is.null(w) && !.weights_are_uniform(w)) {
    return(list(text = "no constraint from Proposition 2.2 (panel has non-uniform weights)", certificate = NA))
  }
  du <- decision_breakdown(L, a = champ)            # equal weights: what Prop 2.2 is proved for
  ku <- du$k; ru <- du$binding_opponent
  if (ku == 0) {
    return(list(text = sprintf("no constraint from Proposition 2.2 (with equal weights, %s does not lead %s: k*=0)",
                               disp[[champ]], disp[[ru]]), certificate = NA))
  }
  cert <- prop22_certifies(ku, T)
  text <- if (isTRUE(cert)) {
    "certifies non-significance at the 5% level (Prop. 2.2, no simulation)"
  } else if (isFALSE(cert)) {
    "does not certify non-significance at the 5% level"
  } else {
    "no constraint from Proposition 2.2 at this k*"
  }
  if (ku == k && identical(ru, opp)) return(list(text = text, certificate = cert))
  list(text = sprintf("for the equal-weights statistic, %s vs %s has k*=%d: %s", disp[[champ]], disp[[ru]],
                      as.integer(ku), text), certificate = cert)
}


#' One-screen summary of a loss_panel
#'
#' VERDICT (identification), LEADERBOARD (mean loss / in-MCS / periods won), RESOLUTION (observed
#' edge vs MDE, MCB bound), PIVOT (k*, named periods or largest contributor, a Proposition 2.2
#' certificate computed on the equal-weights decision for the printed champion, concentration_share,
#' pivot_agreement).
#'
#' @param panel A `loss_panel` object (not a raw list -- this function reads `$weights`/`$labels`).
#' @param alpha Significance level for the Model Confidence Set.
#' @param full Accepted for forward compatibility; unused (the default view is the compact one).
#' @param seed RNG seed for every bootstrap this function runs internally: the Model Confidence
#'   Set bootstrap behind VERDICT/`fragility_read`, and the `pivot_agreement()` subsample
#'   bootstrap behind PIVOT's `pivot_agreement:` line. On a borderline panel the verdict can
#'   depend on the seed (see `?mcs`, "Adversarial use"); try a few seeds if it matters.
#' @return A character string of class `selectionfragility_report` (the report text) with a
#'   `print` method, so both `report(panel)` (auto-printed at the console) and
#'   `print(report(panel))` display the formatted report; `cat(report(panel))` also works.
#' @seealso [loss_panel()] to build `panel`; [fragility()] for the full set of diagnostic fields
#'   in list form rather than formatted text; [compare()] for a run-over-run version of this check.
#' @examples
#' # Ten years of losses for three models: ar1 is steady, nbeats wins nine of the ten years
#' # but one shock-year loss (2.60) is large enough that ar1 wins on the pooled mean anyway,
#' # ets is uniformly worse. The panel is small, so expect one small-sample warning.
#' L <- list(
#'   ar1    = c(1.00, 0.98, 1.02, 1.01, 0.99, 1.03, 0.97, 1.00, 1.02, 0.98),
#'   nbeats = c(0.90, 0.88, 0.92, 0.91, 0.89, 0.93, 0.87, 0.90, 2.60, 0.88),
#'   ets    = c(1.20, 1.18, 1.22, 1.21, 1.19, 1.23, 1.17, 1.20, 1.22, 1.18)
#' )
#' panel <- loss_panel(L)
#' report(panel)   # auto-prints; print(report(panel))/cat(report(panel)) also work
#' @export
report <- function(panel, alpha = 0.10, full = FALSE, seed = 0) {
  if (!inherits(panel, "loss_panel")) {
    stop(sprintf("report() expects a loss_panel, got %s. Build one first with loss_panel(...).", class(panel)[1]), call. = FALSE)
  }
  # Validate first: the MCS calls below catch errors, which would turn a typo into a half-filled
  # report.
  .validate_alpha(alpha)
  .validate_seed(seed, "report(): seed")
  L <- panel$losses
  w <- panel$weights
  labels <- panel$labels
  models <- names(L)
  K <- length(models)
  T <- length(labels)

  mcs_error <- NULL
  survivors <- character(0); msize <- NULL; ident <- NULL
  # Both the VERDICT call and resolution_report() run .run_mcs_arch() on the same panel and raise
  # the same warnings; collect them and re-emit each unique message once.
  warn_msgs <- character(0)
  .collect_warning <- function(w) {
    warn_msgs <<- c(warn_msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  }
  mcs_res <- withCallingHandlers(
    tryCatch(.run_mcs_arch(L, alpha = alpha, w = w, seed = seed), error = .unless_internal(function(e) e)),
    warning = .collect_warning
  )
  if (inherits(mcs_res, "error")) {
    ident <- NULL; msize <- NULL; survivors <- character(0)
    mcs_error <- conditionMessage(mcs_res)
  } else {
    survivors <- mcs_res
    msize <- length(survivors)
    ident <- isTRUE(msize == 1L)
  }
  u_ <- .scale_weights(w)  # S2 (parity/PARITY.md 8.2): exact means on the scaled weights
  su_ <- .xsum(u_)
  means <- stats::setNames(vapply(models, function(m) .xwmean(as.numeric(L[[m]]), u_, su_), numeric(1)), models)
  wins <- .strict_win_counts(L)
  champ <- pooled_winner(L, w)

  res <- withCallingHandlers(
    tryCatch(
      resolution_report(L, w, alpha = 0.05, power = 0.80, mcs_alpha = alpha, mcs_seed = seed),
      error = .unless_internal(function(e) list(resolved = FALSE, observed_edge = NaN, mde = NaN,
                                                significance_boundary = NaN, binding_rival = NULL,
                                                identified = NULL, fragility_read = "undetermined"))
    ),
    warning = .collect_warning
  )
  for (msg in unique(warn_msgs)) warning(msg, call. = FALSE)

  lines <- character(0)
  if (is.null(mcs_error)) {
    lines <- c(lines, sprintf("VERDICT: %s (MCS size %d of %d)", if (ident) "identified" else "not identified", msize, K))
    if (!isTRUE(res$resolved)) {
      lines <- c(lines, "  (see RESOLUTION below -- identification alone does not mean the edge is",
                 "   powered at this sample size)")
    } else if (!isTRUE(ident)) {
      # Resolved but not identified: the edge over one rival does not rule out the others.
      lines <- c(lines, "  (see RESOLUTION below -- a powered edge over the binding rival alone does",
                 "   not mean the MCS bootstrap can rule out every other model; VERDICT and",
                 "   RESOLUTION answer different questions and can legitimately disagree)")
    }
  } else {
    lines <- c(lines, sprintf("VERDICT: not available for this panel -- %s", mcs_error))
  }
  lines <- c(lines, "")
  lines <- c(lines, "LEADERBOARD")
  ordered <- models[order(means[models])]
  padded <- stats::setNames(sprintf("%-15s", ordered), ordered)
  collisions <- ordered[sapply(ordered, function(m) sum(padded == padded[m]) > 1)]
  # Escape names that collide after padding or contain control characters, so every row is one
  # unambiguous line.
  has_control_char <- .has_control_char(ordered)
  needs_escape <- ordered %in% collisions | has_control_char
  disp <- stats::setNames(
    ifelse(needs_escape, encodeString(ordered, quote = "'"), ordered),
    ordered
  )
  for (mm in ordered) {
    flag <- if (!is.null(mcs_error)) "n/a" else if (mm %in% survivors) "in MCS" else "excluded"
    marker <- if (mm == champ) " (champion)" else ""
    lines <- c(lines, sprintf("  %-15s mean=%.4f  %-9s  periods won=%d%s", disp[mm], means[mm], flag, wins[mm], marker))
  }
  lines <- c(lines, "")
  lines <- c(lines, "RESOLUTION")
  edge_txt <- sprintf("observed edge %s vs MDE@80%% power %s", .fmt_pct(res$observed_edge), .fmt_pct(res$mde))
  if (isTRUE(res$resolved) && !is.null(res$observed_edge) && is.finite(res$observed_edge) && res$observed_edge <= 0) {
    lines <- c(lines, sprintf("  %s -- resolved: no edge exists (the champion ties its binding rival exactly)", edge_txt))
  } else if (isTRUE(res$resolved)) {
    lines <- c(lines, sprintf("  %s -- resolved", edge_txt))
  } else {
    lines <- c(lines, sprintf("  %s -- cannot determine at this sample size", edge_txt))
  }
  bound_res <- tryCatch(mcb_bound(L, w), error = .unless_internal(function(e) e))
  if (inherits(bound_res, "error")) {
    lines <- c(lines, sprintf("  MCB bound: not available -- %s", conditionMessage(bound_res)))
  } else if (isTRUE(res$resolved)) {
    lines <- c(lines, sprintf("  MCB bound: the champion's true edge over the binding rival may be as large as %s, at 95%% confidence", .fmt_pct(bound_res)))
  } else {
    # R1/R2 GATE ADDED 2026-12-01 (pre-release claim-fidelity review, CONFIRMED): mcb_bound is a
    # one-sided UPPER confidence bound. Printed bare next to a "cannot determine" / "not identified"
    # verdict it reads as "a real, maybe-large edge exists" -- the misread the rest of the report
    # prevents. When the edge is NOT resolved, frame it as an upper limit only. Mirrors the Python twin.
    lines <- c(lines, sprintf(paste0(
      "  MCB bound: the champion's true edge over the binding rival is at most %s (one-sided 95%% ",
      "upper bound) -- an upper limit only; it does NOT establish that a real edge exists ",
      "(see VERDICT/RESOLUTION above)."), .fmt_pct(bound_res)))
  }
  # Always printed. Uniform-weight panels get no other runtime signal of autocorrelation, and a
  # lag-1 ACF check would fire on noise at typical T (its null SD is ~0.29 at T=12, ~0.18 at T=30).
  lines <- c(lines, "  (RESOLUTION assumes no autocorrelation in the per-period loss differential;",
             "   see ?resolution_report's Assumption section -- this is NOT checked at runtime)")
  lines <- c(lines, "")
  lines <- c(lines, "PIVOT")
  # On a k*-tie, the opponent named by decision_breakdown() (alphabetical tie-break) can differ from
  # the one concentration_share()/pivot_agreement() use (largest margin); see decision_breakdown()'s
  # Limitation section. RESOLUTION uses a third rule (closest pooled mean).
  db <- decision_breakdown(L, w, a = champ)
  k <- db$k; opp <- db$binding_opponent; removed <- db$removed
  label_fmt <- .label_format(labels) %||% "%Y-%m"
  if (k == 0 || is.null(opp)) {
    lines <- c(lines, "  k*=0 -- no strict pooled winner (an exact or effective tie); nothing is pivotal")
  } else {
    if (k <= 5) {
      resp <- paste(.escape_control_chars(.disambiguate_labels(labels[sort(removed)], fmt = label_fmt)), collapse = ", ")
      period_txt <- sprintf("k*=%d of %d periods (%s)", k, T, resp)
    } else {
      la <- as.numeric(L[[champ]]); lb <- as.numeric(L[[opp]])
      c_ <- u_ * (lb - la)  # H2 (parity/PARITY.md 8.7.2): the largest-contributor vector uses the scaled weights
      top_i <- which.max(c_)
      period_txt <- sprintf("k*=%d of %d periods (largest single contributor: %s)", k, T, .escape_control_chars(.fmt_label(labels[[top_i]], fmt = label_fmt)))
    }
    if (identical(res$fragility_read, "undetermined")) {
      reason <- if (!is.null(mcs_error)) {
        "MCS unavailable for this panel (see VERDICT above)"
      } else if (!isTRUE(ident)) {
        "not identified (MCS size > 1)"
      } else {
        "observed edge below MDE at this sample size"
      }
      lines <- c(lines, sprintf("  %s -- fragility read UNDETERMINED (%s); see VERDICT/RESOLUTION above before treating this as evidence either way", period_txt, reason))
    } else {
      # H1 (parity/PARITY.md 8.6): Prop 2.2 is proved for the UNWEIGHTED k*, so the certificate is
      # computed by one helper on the equal-weights decision for the printed champion, and names that
      # decision whenever it differs from the printed (weighted) k* and rival.
      ct <- .prop22_certificate_text(L, w, champ, k, opp, T, disp)
      cert <- ct$certificate; cert_txt <- ct$text
      lines <- c(lines, sprintf("  %s -- %s", period_txt, cert_txt))
      if (isTRUE(cert)) {
        # RESOLUTION (sample variance, one-sided t) and Prop 2.2 (population variance, two-sided z)
        # are different tests and can disagree on the same pair.
        lines <- c(lines, paste0(
          "    (not a contradiction -- RESOLUTION's \"resolved\" and this certificate use ",
          "different variance conventions and critical values; see ?prop22_certifies)"
        ))
      }
      cs <- concentration_share(L, w)
      pa <- pivot_agreement(L, w, seed = seed)
      lines <- c(lines, sprintf("  concentration_share: %s of the margin comes from the single largest-contribution period", .fmt_pct(cs)))
      if (!is.na(pa)) {
        lines <- c(lines, sprintf("  pivot_agreement: %s of subsamples name the same pivotal period", .fmt_pct(pa)))
      }
    }
  }
  structure(paste(lines, collapse = "\n"), class = "selectionfragility_report")
}

#' @export
print.selectionfragility_report <- function(x, ...) {
  cat(unclass(x), "\n", sep = "")
  invisible(x)
}
