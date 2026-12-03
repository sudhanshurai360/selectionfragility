# Vectorised correctly rounded (round-half-even) sum, pure R.
# Phase 1: Rump-Ogita-Oishi ExtractVector, repeated until the remainder vector is all zero.
#   Each pass splits p = q + p' exactly; sum(q) is exact in double (all q are multiples of
#   ulp(sigma)/2 and |sum q| < sigma), so sum() is only ever applied to exact-sum vectors.
# Phase 2: the few exact pass totals (<= ~40) are combined by Shewchuk/CPython msum, scalar.
.pow2ceil <- function(m) {            # smallest 2^e >= m, exact, m > 0 finite
  e <- ceiling(log2(m))
  if (2^e < m) e <- e + 1
  while (e > -1074 && 2^(e - 1) >= m) e <- e - 1
  e
}
.msum <- function(x) {                 # CPython math.fsum core, finite input
  partials <- numeric(0)
  for (xi in x) {
    np <- 0L; newp <- numeric(length(partials) + 1L)
    for (y in partials) {
      if (abs(xi) < abs(y)) { t <- xi; xi <- y; y <- t }
      hi <- xi + y; lo <- y - (hi - xi)
      if (lo != 0) { np <- np + 1L; newp[np] <- lo }
      xi <- hi
    }
    np <- np + 1L; newp[np] <- xi
    partials <- newp[seq_len(np)]
  }
  n <- length(partials); hi <- 0
  if (n > 0) {
    hi <- partials[n]; n <- n - 1L; lo <- 0
    while (n > 0) {
      x <- hi; y <- partials[n]; n <- n - 1L
      hi <- x + y; yr <- hi - x; lo <- y - yr
      if (lo != 0) break
    }
    if (n > 0 && ((lo < 0 && partials[n] < 0) || (lo > 0 && partials[n] > 0))) {
      y <- lo * 2; x <- hi + y; yr <- x - hi
      if (y == yr) hi <- x
    }
  }
  if (hi == 0) 0 else hi                # +0.0 for any zero result
}
.fsum_new <- function(p) {
  n <- length(p)
  if (n == 0L) return(0)
  Mexp <- ceiling(log2(n + 2)); if (2^Mexp < n + 2) Mexp <- Mexp + 1
  taus <- numeric(0)
  repeat {
    mu <- max(abs(p))
    if (mu == 0) break
    sigma <- 2^(Mexp + .pow2ceil(mu))   # spec trigger must guarantee this is finite
    q <- (sigma + p) - sigma
    p <- p - q
    taus <- c(taus, sum(q))             # exact
  }
  .msum(taus)
}
