# Candidate exact sums in pure R. All return the correctly rounded sum (math.fsum's bits).
source(file.path(.ev_dir, "fsum_extract.R"))  # .msum
.passes <- 0L
.frexp_e <- function(m) { e <- as.integer(floor(log2(m))) + 1L; while (m / 2^e >= 1) e <- e + 1L; while (m / 2^e < 0.5) e <- e - 1L; e }
.bexp <- function(m) { e <- .frexp_e(m); if (m / 2^e == 0.5) e - 1L else e }

# ---- today's plan: repeated ExtractVector (8.1 / 8.7.1) ----
.xsum_rex <- function(p) {
  n <- length(p); if (n == 0L) return(0)
  M <- .bexp(n + 2); taus <- numeric(0)
  repeat { mu <- max(abs(p)); if (mu == 0) break
    sigma <- 2^(M + .bexp(mu)); q <- (sigma + p) - sigma; p <- p - q
    taus <- c(taus, sum(q)); .passes <<- .passes + 1L }
  .msum(taus)
}
.xsum_rows_rex <- function(P) {  # K x n matrix (8.7.1 K-row form)
  K <- nrow(P); n <- ncol(P); M <- .bexp(n + 2); parts <- vector("list", K)
  repeat {
    mu <- apply(abs(P), 1, max); live <- which(mu > 0); if (!length(live)) break
    b <- vapply(mu[live], .bexp, 1L); sig <- numeric(K); sig[live] <- 2^(M + b)
    q <- (sig + P) - sig; P <- P - q; t <- rowSums(q); .passes <<- .passes + 1L
    for (i in live) parts[[i]] <- c(parts[[i]], t[i])
  }
  vapply(parts, function(p) if (is.null(p)) 0 else .msum(p), 0)
}

# ---- GGE: global-grid extraction ----
# Window g (0-based) = [2^E_g, 2^E_{g+1}), E_g = -1074 + g W, W = 52 - M. Element pieces in window g
# are integer multiples of 2^E_g of size <= (2^W + 1) 2^E_g, so any sum of <= n of them is exact.
.gge_tab <- new.env()
.gge_tables <- function(W) {
  key <- as.character(W); t <- .gge_tab[[key]]
  if (is.null(t)) {
    G <- (1023L + 1074L) %/% W + 2L
    E <- -1074 + (0:(G - 1L)) * W                 # window floors (exponents)
    brk <- 2^E                                     # exact for E >= -1074 (spec 8.7.2: R 2^k exact)
    brk <- brk[is.finite(brk)]
    sig <- ifelse(E + 53 <= 1023, 2^(E + 53), Inf); sig[1] <- 0
    t <- list(G = G, brk = brk, sig = sig); assign(key, t, envir = .gge_tab)
  }
  t
}
.xsum_gge <- function(x, group = c("rowsum", "split")) {
  group <- match.arg(group)
  n <- length(x); if (n == 0L) return(0)
  M <- .bexp(n + 2); W <- 52L - M; tb <- .gge_tables(W)
  r <- x
  gi <- findInterval(abs(r), tb$brk); gi[gi < 1L] <- 1L      # 1-based window index; zeros -> window 0
  if (!is.finite(tb$sig[max(gi)])) return(.xsum_rex(x))      # max|x| >= ~2^(970-W): unreachable under E21
  acc <- numeric(tb$G)
  repeat {
    s <- tb$sig[gi]; q <- (s + r) - s; r <- r - q
    if (group == "rowsum") { rs <- rowsum(q, gi, reorder = FALSE); acc[as.integer(rownames(rs))] <- acc[as.integer(rownames(rs))] + rs[, 1] }
    else { sp <- vapply(split(q, gi), sum, 0); ix <- as.integer(names(sp)); acc[ix] <- acc[ix] + sp }
    .passes <<- .passes + 1L
    if (!any(r != 0)) break
    gi <- gi - 1L; gi[gi < 1L] <- 1L
  }
  .msum(acc[acc != 0])
}
# rowsum without names: group ids passed as ugroup in fixed order (all G ids), so no rownames parsing
.rsum <- function(q, gi, ug) rowsum(q, gi, reorder = FALSE)   # placeholder (see .xsum_gge2)
.xsum_gge2 <- function(x) {   # leaner: tabulate-free, uses rowsum with integer ugroup via reorder=TRUE (sorted ids)
  n <- length(x); if (n == 0L) return(0)
  M <- .bexp(n + 2); W <- 52L - M; tb <- .gge_tables(W)
  r <- x
  gi <- findInterval(abs(r), tb$brk); gi[gi < 1L] <- 1L
  if (!is.finite(tb$sig[max(gi)])) return(.xsum_rex(x))
  acc <- numeric(tb$G)
  repeat {
    s <- tb$sig[gi]; q <- (s + r) - s; r <- r - q
    ug <- sort(unique(gi)); acc[ug] <- acc[ug] + rowsum(q, gi, reorder = TRUE)[, 1]
    .passes <<- .passes + 1L
    if (!any(r != 0)) break
    gi <- gi - 1L; gi[gi < 1L] <- 1L
  }
  .msum(acc[acc != 0])
}
# K-row form: P is K x n; one GGE over all K*n entries keyed (row, window).
.xsum_rows_gge <- function(P) {
  K <- nrow(P); n <- ncol(P); if (n == 0L) return(numeric(K))
  M <- .bexp(n + 2); W <- 52L - M; tb <- .gge_tables(W); G <- tb$G
  r <- as.vector(P)                                     # column-major: entry (k, t) at (t-1)K + k
  gi <- findInterval(abs(r), tb$brk); gi[gi < 1L] <- 1L
  if (!is.finite(tb$sig[max(gi)])) return(apply(P, 1, .xsum_rex))
  off <- rep.int((0:(K - 1L)) * G, n)
  acc <- numeric(K * G)
  repeat {
    s <- tb$sig[gi]; q <- (s + r) - s; r <- r - q
    key <- gi + off; ug <- sort(unique(key)); acc[ug] <- acc[ug] + rowsum(q, key, reorder = TRUE)[, 1]
    .passes <<- .passes + 1L
    nz <- r != 0; if (!any(nz)) break
    gi <- gi - 1L; gi[gi < 1L] <- 1L
  }
  A <- matrix(acc, G, K)
  vapply(seq_len(K), function(k) { a <- A[, k]; .msum(a[a != 0]) }, 0)
}
tmin <- function(f, r = 5) { b <- Inf; for (i in seq_len(r)) { t0 <- Sys.time(); f(); b <- min(b, as.numeric(Sys.time() - t0, units = "secs")) }; b }

# ---- today's plan + certified early exit ----
# Before a further pass (once >= check_from pass totals exist): beta = 2^M max|p| >= |sum p|; if
# RN(T - beta) == RN(T + beta), with T the exact sum of the pass totals, RN(T + sum p) equals it
# (RN is monotone).
.ee_exits <- 0L
.xsum_ee <- function(p, check_from = 2L, betaexp = 0L) {
  n <- length(p); if (n == 0L) return(0)
  M <- .bexp(n + 2); taus <- numeric(0); twoM <- 2^(M + betaexp)
  repeat { mu <- max(abs(p)); if (mu == 0) break
    nt <- length(taus)
    if (nt >= check_from && (nt <= 3L || bitwAnd(nt, nt - 1L) == 0L)) {   # check at 2, 3, 4, 8, 16, ... pass totals
      b <- mu * twoM; lo <- .msum(c(taus, -b))
      if (lo == .msum(c(taus, b))) { .ee_exits <<- .ee_exits + 1L; return(lo) }
    }
    sigma <- 2^(M + .bexp(mu)); q <- (sigma + p) - sigma; p <- p - q
    taus <- c(taus, sum(q)); .passes <<- .passes + 1L }
  .msum(taus)
}
.xsum_rows_ee <- function(P, check_from = 2L) {  # K x n, K-row form with per-row early exit
  K <- nrow(P); n <- ncol(P); M <- .bexp(n + 2); twoM <- 2^M; parts <- vector("list", K)
  out <- numeric(K); done <- logical(K); np <- 0L
  repeat {
    mu <- apply(abs(P), 1, max); live <- which(mu > 0 & !done)
    if (np >= check_from) for (i in live) {
      b <- mu[i] * twoM; lo <- .msum(c(parts[[i]], -b))
      if (lo == .msum(c(parts[[i]], b))) { out[i] <- lo; done[i] <- TRUE; P[i, ] <- 0 }
    }
    live <- which(mu > 0 & !done); if (!length(live)) break
    b <- vapply(mu[live], .bexp, 1L); sig <- numeric(K); sig[live] <- 2^(M + b)
    q <- (sig + P) - sig; P <- P - q; t <- rowSums(q); .passes <<- .passes + 1L; np <- np + 1L
    for (i in live) parts[[i]] <- c(parts[[i]], t[i])
  }
  for (i in which(!done)) out[i] <- if (is.null(parts[[i]])) 0 else .msum(parts[[i]])
  out
}
