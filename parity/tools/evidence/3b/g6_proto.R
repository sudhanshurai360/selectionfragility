# Draft-6 R prototype: .p2 table, clamped frexp helper, S with certified exit from 1 total (schedule 1,2,3,4,8,...)
source(file.path(.ev_dir, "fsum_extract.R"))
.P2 <- local({ up <- numeric(1024); up[1] <- 1; for (i in 2:1024) up[i] <- up[i-1] * 2
  dn <- numeric(1074); x <- 1; for (i in 1:1074) { x <- x / 2; dn[i] <- x }; c(rev(dn), up) })  # index k+1075
.p2 <- function(k) .P2[k + 1075L]
.frexp_e <- function(m) { if (!(m > 0)) stop("internal"); if (m >= .p2(1023L)) return(1024L)
  e <- min(as.integer(floor(log2(m))) + 1L, 1023L); while (m / .p2(e) >= 1) e <- e + 1L; while (m / .p2(e) < 0.5) e <- e - 1L; e }
.bexp <- function(m) { e <- .frexp_e(m); if (e == 1024L) { if (m == .p2(1023L)) 1023L else 1024L } else if (m / .p2(e) == 0.5) e - 1L else e }
ST <- new.env(); ST$passes <- 0L; ST$exits <- 0L; ST$checks <- 0L
.xsum6 <- function(p, check_from = 1L) {
  n <- length(p); if (n == 0L) return(0)
  mu <- max(abs(p)); if (is.na(mu)) stop("nonfinite"); if (mu == 0) return(0)
  Mx <- .bexp(n + 2); tw <- .p2(Mx); taus <- numeric(0); ST$passes <- 0L
  repeat {
    nt <- length(taus)
    if (nt >= 1L) { mu <- max(abs(p)); if (mu == 0) break }
    if (nt >= check_from && (nt <= 4L || bitwAnd(nt, nt - 1L) == 0L)) {
      ST$checks <- ST$checks + 1L
      b <- mu * tw; lo <- .msum(c(taus, -b))
      if (lo == .msum(c(taus, b))) { ST$exits <- ST$exits + 1L; return(lo) } }
    sigma <- .p2(Mx + .bexp(mu)); q <- (sigma + p) - sigma; p <- p - q
    taus <- c(taus, sum(q)); ST$passes <- ST$passes + 1L }
  .msum(taus)
}
.xsum5 <- function(p) .xsum6(p, check_from = 2L)
scale_w <- function(w) { m <- max(w); if (!(m > 0)) stop("weights are all zero"); e <- .frexp_e(m); k <- 1L - e
  if (k <= 1023L) w * .p2(k) else (w * .p2(1023L)) * .p2(k - 1023L) }
FLOOR <- 1e-12
mk_pw <- function(S) function(L, w) { u <- scale_w(w); su <- S(u)
  means <- vapply(L, function(x) S(x * u) / su, 0)
  nm <- sort(names(L)); best_m <- nm[which.min(means[nm])]; best <- means[[best_m]]
  min(names(L)[means - best <= (FLOOR * (abs(best) + abs(means))) / 2]) }
panel <- function(K, T) { t <- 1:T; L <- lapply(1:K, function(k) 1 + k / 100 + ((7919 * t + 104729 * k) %% 1009) / 1009 - 0.5); names(L) <- paste0("m", 1:K); L }
decay <- function(n, r) { w <- numeric(n); w[n] <- 1; for (i in (n - 1):1) w[i] <- w[i + 1] * r; w }
tmin <- function(f, r = 7) { b <- Inf; for (i in seq_len(r)) { t0 <- Sys.time(); f(); b <- min(b, as.numeric(Sys.time() - t0, units = "secs")) }; b }
ST$fire_at <- integer(0)
.xsum6f <- function(p) {   # draft 6 schedule; with 1 total the check is the plain IEEE adds (msum of 2 terms = RN(a+b))
  n <- length(p); if (n == 0L) return(0)
  mu <- max(abs(p)); if (is.na(mu)) stop("nonfinite"); if (mu == 0) return(0)
  Mx <- .bexp(n + 2); tw <- .p2(Mx); taus <- numeric(0); ST$passes <- 0L
  repeat {
    nt <- length(taus)
    if (nt >= 1L) { mu <- max(abs(p)); if (mu == 0) break }
    if (nt == 1L) { b <- mu * tw; lo <- taus - b; if (lo == taus + b) { ST$fire_at <- c(ST$fire_at, 1L); return(lo) } }
    else if (nt >= 2L && (nt <= 4L || bitwAnd(nt, nt - 1L) == 0L)) {
      b <- mu * tw; lo <- .msum(c(taus, -b))
      if (lo == .msum(c(taus, b))) { ST$fire_at <- c(ST$fire_at, nt); return(lo) } }
    sigma <- .p2(Mx + .bexp(mu)); q <- (sigma + p) - sigma; p <- p - q
    taus <- c(taus, sum(q)); ST$passes <- ST$passes + 1L }
  .msum(taus)
}
