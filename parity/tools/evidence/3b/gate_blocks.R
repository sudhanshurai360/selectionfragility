# Building-block limits (8.7.6, G1-G5 3.0 / 5.0): public pooled_winner, today's code against a prototype with a
# K-row exact sum (extraction at every n), validation kept. Pinned unweighted data (2026-11-20 measurement, pw_r.R).
# Usage: Rscript gate_blocks.R <R package dir, e.g. a git archive of 8e54944>
.ev_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
pkg <- commandArgs(TRUE)[1]
suppressMessages(devtools::load_all(pkg, quiet = TRUE)); cat("package:", basename(normalizePath(pkg)), "\n")
source(file.path(.ev_dir, "fsum_extract.R")); ns <- asNamespace("selectionfragility")
fsum_rows <- function(P) {          # row-wise extraction, then msum per row
  n <- ncol(P); K <- nrow(P); parts <- vector("list", K)
  Mexp <- ceiling(log2(n + 2)); if (2^Mexp < n + 2) Mexp <- Mexp + 1
  repeat {
    mu <- apply(abs(P), 1, max); live <- mu > 0
    if (!any(live)) break
    e <- vapply(mu, function(m) if (m > 0) .pow2ceil(m) else 0, 0)
    sigma <- ifelse(live, 2^(Mexp + e), 0)
    q <- (sigma + P) - sigma; P <- P - q; t <- rowSums(q)
    for (i in which(live)) parts[[i]] <- c(parts[[i]], t[i])
  }
  vapply(parts, function(p) if (is.null(p)) 0 else .msum(p), 0)
}
pw <- function(L, w = NULL) {
  up <- ns$.unwrap_panel(L, w); L <- up$L; w <- up$w; L <- ns$.as_loss_dict(L)
  T <- ns$.validate_losses(L, w); w <- if (is.null(w)) rep(1, T) else as.numeric(w)
  X <- rbind(do.call(rbind, lapply(L, as.numeric)) * rep(w, each = length(L)), w)
  s <- fsum_rows(X); means <- setNames(s[seq_along(L)] / s[length(s)], names(L))
  best <- min(means); best_m <- names(sort(means))[1]
  sort(names(L)[(means - best) <= ns$.MARGIN_REL_FLOOR * (abs(means[best_m]) + abs(means)) / 2], method = "radix")[1]
}
tm <- function(f, r) min(replicate(7, { t0 <- Sys.time(); for (i in 1:r) f(); as.numeric(Sys.time() - t0) / r }))
for (cfg in list(c(2, 12), c(5, 200), c(10, 5000), c(10, 60000))) {
  K <- cfg[1]; T <- cfg[2]; t <- 1:T
  L <- setNames(lapply(1:K, function(k) 1 + k/100 + ((7919 * t + 104729 * k) %% 1009) / 1009 - 0.5), paste0("m", 1:K))
  stopifnot(identical(pw(L), ns$pooled_winner(L)))
  r <- max(3, 20000 %/% T); a <- tm(function() ns$pooled_winner(L), r); b <- tm(function() pw(L), r)
  cat(sprintf("R public pooled_winner K=%d T=%d: today %.0fus, exact %.0fus (%.2fx)\n", K, T, a * 1e6, b * 1e6, b / a))
}
cat("load:", system("sysctl -n vm.loadavg", intern = TRUE), "\n")
