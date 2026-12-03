# G5 limits (8.7.6): winner_stability-like and pivot_agreement-like loops, today vs plan without exit (rex) vs
# certified early exit (ee). Usage: Rscript g5_loops.R <R package dir, e.g. a git archive of 8e54944> [all|ws|pv]
.ev_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
pkg <- commandArgs(TRUE)[1]
suppressMessages(devtools::load_all(pkg, quiet = TRUE)); cat("package:", basename(normalizePath(pkg)), "\n")
source(file.path(.ev_dir, "kstar.R"))
panel <- function(K, T) { t <- 1:T; L <- lapply(1:K, function(k) 1 + k/100 + ((7919*t + 104729*k) %% 1009)/1009 - 0.5); names(L) <- paste0("m", 1:K); L }
wts <- function(T, shape) if (shape == "typical") 1 + ((1:T) %% 7) / 7 else 0.99^(T - 1:T)
winner_from_means <- function(means) { best <- min(means); bm <- names(sort(means))[1]
  sc <- (abs(means[bm]) + abs(means)) / 2; sort(names(means)[(means - best) <= 1e-12 * sc], method = "radix")[1] }
core_rows <- function(S) function(L, w) { e <- .frexp_e(max(w)); u <- w * 2^(1 - e); su <- S(u); winner_from_means(vapply(L, function(x) S(x * u) / su, 0)) }
db_core <- function(S, search) function(L, w) { a <- core_rows(S)(L, w)
  ks <- vapply(setdiff(names(L), a), function(m) kstar(L[[a]], L[[m]], w, S, search)$k, 1L); c(a, min(ks)) }
best_of <- function(fn, reps = 3) { r <- fn(); b <- Inf; for (i in seq_len(reps)) { t0 <- Sys.time(); r <- fn(); b <- min(b, as.numeric(Sys.time() - t0, units = "secs")) }; list(t = b, r = r) }
args <- commandArgs(TRUE); only <- if (length(args) > 1) args[2] else "all"
for (cfg in list(c(5000, 50, 10), c(60000, 10, 3))) for (shape in c("typical", "decay")) {
  T <- cfg[1]; NB <- cfg[2]; NP <- cfg[3]; L <- panel(10, T); w <- wts(T, shape); blk <- max(1, round(T^(1/3)))
  set.seed(1); idxs <- lapply(1:NB, function(i) .block_resample_idx(T, blk)); subs <- lapply(1:NP, function(i) sort(sample.int(T, round(0.8 * T))))
  if (only %in% c("all", "ws")) {
    ws <- list(today = function(L, w) pooled_winner(L, w), "plan(rex)" = core_rows(.xsum_rex), ee = core_rows(.xsum_ee))
    res <- lapply(names(ws), function(nm) { f <- ws[[nm]]; reps <- if (nm == "plan(rex)" && shape == "decay" && T > 10000) 1 else 3
      best_of(function() vapply(idxs, function(i) f(lapply(L, function(v) v[i]), w[i]), ""), reps) }); names(res) <- names(ws)
    stopifnot(identical(res$today$r, res$ee$r), identical(res$today$r, res[["plan(rex)"]]$r))
    b <- res$today$t / NB
    cat(sprintf("R winner_stability-like T=%d %-7s: %s\n", T, shape, paste(sprintf("%s %6.2fms/res x2000=%6.1fs (%4.2fx)", names(res),
      sapply(res, `[[`, "t") / NB * 1e3, sapply(res, `[[`, "t") / NB * 2000, sapply(res, `[[`, "t") / NB / b), collapse = " | ")))
  }
  if (only %in% c("all", "pv")) {
    pv <- list(today = function(L, w) { r <- .champ_opp_contributions(L, w); r$opp }, "plan(rex+bisect)" = db_core(.xsum_rex, "bisect"), "ee+verify" = db_core(.xsum_ee, "verify"))
    res <- lapply(names(pv), function(nm) { f <- pv[[nm]]; reps <- if (T > 10000) 1 else 2
      best_of(function() lapply(subs, function(i) f(lapply(L, function(v) v[i]), w[i])), reps) }); names(res) <- names(pv)
    stopifnot(identical(res[["plan(rex+bisect)"]]$r, res[["ee+verify"]]$r))
    b <- res$today$t / NP
    cat(sprintf("R pivot-like          T=%d %-7s: %s\n", T, shape, paste(sprintf("%s %7.1fms/sub x200=%6.1fs (%4.2fx)", names(res),
      sapply(res, `[[`, "t") / NP * 1e3, sapply(res, `[[`, "t") / NP * 200, sapply(res, `[[`, "t") / NP / b), collapse = " | ")))
  }
}
cat("load:", system("sysctl -n vm.loadavg", intern = TRUE), "\n")
