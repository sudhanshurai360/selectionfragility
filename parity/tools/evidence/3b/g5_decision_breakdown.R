# G5 decision_breakdown limit (8.7.6): today vs k* search prototypes (rex/ee sums, bisect/verify).
# Usage: Rscript g5_decision_breakdown.R <R package dir, e.g. a git archive of 8e54944>
.ev_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
pkg <- commandArgs(TRUE)[1]
suppressMessages(devtools::load_all(pkg, quiet = TRUE)); cat("package:", basename(normalizePath(pkg)), "\n")
source(file.path(.ev_dir, "kstar.R"))
panel <- function(K, T) { t <- 1:T; L <- lapply(1:K, function(k) 1 + k/100 + ((7919*t + 104729*k) %% 1009)/1009 - 0.5); names(L) <- paste0("m", 1:K); L }
for (T in c(5000L, 60000L)) for (shape in c("unit", "typical", "decay")) {
  L <- panel(10, T); t <- 1:T; w <- switch(shape, unit = rep(1, T), typical = 1 + (t %% 7) / 7, decay = 0.99^(T - t))
  a <- pooled_winner(L, w); invisible(decision_breakdown(L, w, a = a))
  today <- tmin(function() decision_breakdown(L, w, a = a), 3); k0 <- decision_breakdown(L, w, a = a)$k
  out <- c(); ref <- NULL
  for (sn in c("rex", "ee")) for (s in c("bisect", "verify")) { S <- if (sn == "rex") .xsum_rex else .xsum_ee
    reps <- if (sn == "rex" && shape == "decay" && T > 10000) 1 else 3
    tt <- tmin(function() { .ns <<- 0L; ks <<- lapply(setdiff(names(L), a), function(m) kstar(L[[a]], L[[m]], w, S, s)) }, reps)
    if (is.null(ref)) ref <- ks else stopifnot(identical(ref, ks))
    out <- c(out, sprintf("%s+%s %.1fms (%.1fx, %.1f sums/opp)", sn, s, tt * 1e3, tt / today, .ns / 9)) }
  cat(sprintf("T=%d %-7s decision_breakdown today %.1fms k*=%d (proto %d) | %s\n", T, shape, today * 1e3, k0, min(sapply(ref, `[[`, "k")), paste(out, collapse = " | ")))
}
cat("load:", system("sysctl -n vm.loadavg", intern = TRUE), "\n")
