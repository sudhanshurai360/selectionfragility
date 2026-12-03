# User-facing loop limits (8.7.6, G1-G4 1.5 / 2.0): winner_stability with today's pooled_winner against a prototype
# exact weighted mean (S(w) once per call; "exact" keeps validation, "exact+H5" skips it). Unweighted random normal
# panels (set.seed(3)). Minimum of 3 runs (system.time, as in the 2026-11-20 measurement, probe_r.R).
# Usage: Rscript gate_loops.R <R package dir, e.g. a git archive of 8e54944>
.ev_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
pkg <- commandArgs(TRUE)[1]
suppressMessages(devtools::load_all(pkg, quiet = TRUE)); cat("package:", basename(normalizePath(pkg)), "\n")
source(file.path(.ev_dir, "fsum_extract.R"))
ns <- asNamespace("selectionfragility")
tmin <- function(f, n) min(replicate(n, system.time(f())[[3]]))
orig <- ns$pooled_winner
FLOOR <- ns$.MARGIN_REL_FLOOR
pw_core <- function(L, w) {
  sw <- .fsum_new(w)
  means <- vapply(L, function(x) .fsum_new(x * w) / sw, 0)
  best <- min(means); best_m <- names(sort(means))[1]
  scale <- (abs(means[best_m]) + abs(means)) / 2.0
  sort(names(L)[(means - best) <= FLOOR * scale], method = "radix")[1]
}
pw_valid <- function(L, w = NULL) {
  up <- ns$.unwrap_panel(L, w); L <- up$L; w <- up$w; L <- ns$.as_loss_dict(L)
  T <- ns$.validate_losses(L, w); w <- if (is.null(w)) rep(1, T) else as.numeric(w)
  pw_core(lapply(L, as.numeric), w)
}
for (cfg in list(c(2, 12, 2000), c(5, 200, 2000), c(10, 5000, 200), c(10, 60000, 50))) {
  K <- cfg[1]; T <- cfg[2]; nb <- cfg[3]
  set.seed(3); L <- setNames(lapply(1:K, function(k) rnorm(T, 1 + k / 100)), paste0("m", 1:K))
  res <- list()
  for (nm in c("today", "exact", "exact+H5")) {
    f <- switch(nm, today = orig, exact = pw_valid, "exact+H5" = function(L, w = NULL) pw_core(L, w))
    unlockBinding("pooled_winner", ns); assign("pooled_winner", f, envir = ns); lockBinding("pooled_winner", ns)
    t <- tmin(function() ns$winner_stability(L, n_boot = nb), 3)
    s <- ns$winner_stability(L, n_boot = nb)$stability
    res[[nm]] <- c(t, s)
  }
  unlockBinding("pooled_winner", ns); assign("pooled_winner", orig, envir = ns); lockBinding("pooled_winner", ns)
  cat(sprintf("K=%d T=%d n_boot=%d: %s\n", K, T, nb, paste(sprintf("%s %.3fs (%.2fx, %.4f)", names(res),
      sapply(res, `[`, 1), sapply(res, `[`, 1) / res$today[1], sapply(res, `[`, 2)), collapse = "; ")))
}
cat("load:", system("sysctl -n vm.loadavg", intern = TRUE), "\n")
