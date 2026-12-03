# G6 limit (8.7.6, 2.5): winner_stability-like loops with many models over few periods; today's pooled_winner vs
# the draft-7 prototype exact sum (d7) and with <= 2 pass totals combined by one IEEE addition (d7fast, 8.7.1).
# Usage: Rscript g6.R <R package dir, e.g. a git archive of 8e54944>
.ev_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
pkg <- commandArgs(TRUE)[1]
suppressMessages(devtools::load_all(pkg, quiet = TRUE)); cat("package:", basename(normalizePath(pkg)), "\n")
source(file.path(.ev_dir, "g6_proto.R"))
la <- function() system("sysctl -n vm.loadavg", intern = TRUE)
# draft 7 + final combine of <= 2 totals as one IEEE addition (RN(a+b) == fsum([a,b]))
.xsum7f <- function(p) {
  n <- length(p); if (n == 0L) return(0)
  mu <- max(abs(p)); if (is.na(mu)) stop("nonfinite"); if (mu == 0) return(0)
  Mx <- .bexp(n + 2); tw <- .p2(Mx); taus <- numeric(0)
  repeat {
    nt <- length(taus)
    if (nt >= 1L) { mu <- max(abs(p)); if (mu == 0) break }
    if (nt == 1L) { b <- mu * tw; lo <- taus - b; if (lo == taus + b) return(lo) }
    else if (nt >= 2L && (nt <= 4L || bitwAnd(nt, nt - 1L) == 0L)) {
      b <- mu * tw; lo <- .msum(c(taus, -b)); if (lo == .msum(c(taus, b))) return(lo) }
    sigma <- .p2(Mx + .bexp(mu)); q <- (sigma + p) - sigma; p <- p - q
    taus <- c(taus, sum(q)) }
  if (length(taus) <= 2L) { s <- sum(taus); if (s == 0) 0 else s } else .msum(taus)
}
set.seed(3); bad <- 0; for (i in 1:4000) { n <- sample(c(1:20, 200, 3000), 1); x <- rnorm(n) * 2^sample(-300:300, n, TRUE) * sample(c(1, 0, -1), n, TRUE)
  if (!identical(.xsum7f(x), .xsum6f(x))) bad <- bad + 1 }; cat("fast-final mismatches vs d7:", bad, "\n")
bri <- selectionfragility:::.block_resample_idx
ws <- function(L, w, nb, pw) { T <- length(w); block <- max(1, round(T^(1/3))); set.seed(0); cnt <- 0L
  for (b in seq_len(nb)) { idx <- bri(T, block, circular = TRUE); Lb <- lapply(L, function(v) v[idx]); cnt <- cnt + (pw(Lb, w[idx]) == "m1") }; cnt }
fns <- list(today = selectionfragility::pooled_winner, d7 = mk_pw(.xsum6f), d7fast = mk_pw(.xsum7f))
for (cf in list(c(200,12,200), c(50,12,500), c(200,200,200))) { K <- cf[1]; T <- cf[2]; nb <- cf[3]; L <- panel(K, T); w <- rep(1, T)
  best <- c(today = Inf, d7 = Inf, d7fast = Inf)
  suppressWarnings(for (rep in 1:5) for (nm in names(fns)) { t0 <- Sys.time(); ws(L, w, nb, fns[[nm]]); best[nm] <- min(best[nm], as.numeric(Sys.time() - t0, units = "secs")) })
  cat(sprintf("K=%d T=%d today %.3fs d7 %.2fx d7fast %.2fx | load %s\n", K, T, best[1], best[2]/best[1], best[3]/best[1], la())) }
x <- panel(1, 12)[[1]]; r <- 20000; b <- c(d7 = Inf, f = Inf)
for (i in 1:7) { t0 <- Sys.time(); for (j in 1:r) .xsum6f(x); b[1] <- min(b[1], as.numeric(Sys.time() - t0)); t0 <- Sys.time(); for (j in 1:r) .xsum7f(x); b[2] <- min(b[2], as.numeric(Sys.time() - t0)) }
cat(sprintf("n=12: d7 %.2fus d7fast %.2fus\n", b[1]/r*1e6, b[2]/r*1e6))
