# Exact summation primitives (parity/PARITY.md 8.7.1-8.7.2). Internal; nothing here is exported.
#
# .xsum(x) returns S(x) of parity/PARITY.md 8.7.1: the correctly rounded (round-half-even) value of the
# exact sum of the doubles x, except on the rescaled path (unreachable under E21), where it is
# S(x * 2^-64) * 2^64. The result is unique, so the Python package's _xsum() returns the same bits.

# Number of pass totals formed by the last .xsum() call made from outside .xsum() (0 for empty, all-zero
# or non-finite input). An environment, because a namespace binding is locked in an installed package.
.xsum_state <- new.env(parent = emptyenv())
.xsum_state$passes <- 0L

# The frexp exponent e of a finite m > 0 (m = f * 2^e with f in [0.5, 1)); 1024 for m >= 2^1023.
# Invariant on return (e <= 1023): 2^(e-1) <= m < 2^e. log2() alone is not exact near powers of two, so its
# guess is corrected with exact comparisons against the table (2^(e-1) and 2^e are both in range because
# m >= 2^-1074 gives e >= -1073); the clamp keeps the guess in range (log2(0x1.fffffffffffffp+1022) is
# exactly 1023 in R).
.frexp_e <- function(m) {
  if (!is.numeric(m) || length(m) != 1L || is.na(m) || !(m > 0) || is.infinite(m)) {
    .internal_error(paste0(".frexp_e() needs a finite m > 0, got ", deparse(m)))
  }
  .frexp_e_raw(m)
}

# The same without the argument check, for .xsum()'s hot path, whose m is always one finite double > 0.
.frexp_e_raw <- function(m) {
  if (m >= .P2_1023) return(1024L)
  e <- min(as.integer(floor(log2(m))) + 1L, 1023L)
  while (m >= .P2_TABLE[e + 1075L]) e <- e + 1L  # direct reads: e stays in -1073..1023 (see above)
  while (m < .P2_TABLE[e + 1074L]) e <- e - 1L
  e
}

# Mx = ceil(log2(n + 2)) for a length n. For n + 2 < 2^31, log2() is exact at powers of two and at least
# 6.7e-10 above an integer otherwise (far beyond its rounding error), so ceiling() is exact; larger n uses
# the exact helper.
.ceil_log2_len <- function(n) {
  if (n + 2 < 2147483648) as.integer(ceiling(log2(n + 2))) else .ceil_log2_raw(n + 2)
}

# ceil(log2 m) for a finite m > 0: e - 1 when m is a power of two (m == 2^(e-1)), else e.
.ceil_log2 <- function(m) .ceil_log2_from(m, .frexp_e(m))

# The same without the argument check, for .xsum()'s hot path.
.ceil_log2_raw <- function(m) .ceil_log2_from(m, .frexp_e_raw(m))

.ceil_log2_from <- function(m, e) {
  if (e == 1024L) return(if (m == .P2_1023) 1023L else 1024L)
  if (m == .P2_TABLE[e + 1074L]) e - 1L else e
}

# Correctly rounded sum of finite doubles: a port of CPython's math_fsum, including its half-even
# correction. In the final loop n keeps C's meaning (the number of partials not yet consumed), so C's test
# `n > 0 && p[n-1]` is `n > 0 && partials[n]` here.
.msum <- function(xs) {
  partials <- numeric(0)
  for (x in xs) {
    i <- 0L
    for (y in partials) {
      if (abs(x) < abs(y)) {
        t <- x
        x <- y
        y <- t
      }
      hi <- x + y
      lo <- y - (hi - x)
      if (lo != 0) {
        i <- i + 1L
        partials[i] <- lo
      }
      x <- hi
    }
    partials <- partials[seq_len(i)]
    if (x != 0) partials <- c(partials, x)
  }
  n <- length(partials)
  hi <- 0
  lo <- 0
  if (n > 0L) {
    hi <- partials[n]
    n <- n - 1L
    while (n > 0L) {
      x <- hi
      y <- partials[n]
      n <- n - 1L
      hi <- x + y
      yr <- hi - x
      lo <- y - yr
      if (lo != 0) break
    }
    if (n > 0L && ((lo < 0 && partials[n] < 0) || (lo > 0 && partials[n] > 0))) {
      y <- lo * 2
      x <- hi + y
      yr <- x - hi
      if (y == yr) hi <- x
    }
  }
  hi + 0
}

# The normative check schedule of the certified early exit: 1, 2, 3, 4, then powers of two.
.xsum_check_point <- function(count) count <= 4L || bitwAnd(count, count - 1L) == 0L

# Correctly rounded sum of the exact pass totals: one total is the result, two take one IEEE addition.
.xsum_combine <- function(totals) {
  k <- length(totals)
  if (k == 1L) return(totals[1L])
  if (k == 2L) return(totals[1L] + totals[2L])
  .msum(totals)
}

# Plain path (finite, max|x| > 0, below the rescale trigger): repeated error-free extraction with the
# certified early exit. Returns list(s, k) with k the number of pass totals formed.
.xsum_extract <- function(x, mx = .ceil_log2_len(length(x)), mu1 = max(abs(x)), c1 = .ceil_log2_raw(mu1)) {
  p <- x
  totals <- numeric(0)
  repeat {
    if (length(totals)) {  # the first pass reuses max|x| and its exponent from the trigger check
      mu <- max(abs(p))
      if (mu == 0) break
      cl <- .ceil_log2_raw(mu)
    } else {
      mu <- mu1
      cl <- c1
    }
    k <- length(totals)
    if (k >= 1L && .xsum_check_point(k)) {
      beta <- mu * .P2_TABLE[mx + 1075L]
      if (k == 1L) {
        s_lo <- totals[1L] - beta
        s_hi <- totals[1L] + beta
      } else {
        s_lo <- .msum(c(totals, -beta))
        s_hi <- .msum(c(totals, beta))
      }
      if (s_lo == s_hi) return(list(s = s_lo + 0, k = k))
    }
    sigma <- .P2_TABLE[mx + cl + 1075L]  # exponent in -1074..1022 (rescale trigger)
    q <- (sigma + p) - sigma
    p <- p - q
    totals <- c(totals, sum(q))  # exact in any order and accumulation width: every partial sum fits
  }
  list(s = .xsum_combine(totals) + 0, k = length(totals))
}

.xsum_inner <- function(x) {
  n <- length(x)
  if (n == 0L) return(list(s = 0, k = 0L))
  if (anyNA(x)) {
    if (any(is.na(x) & !is.nan(x))) return(list(s = NA_real_, k = 0L))
    return(list(s = NaN, k = 0L))
  }
  m <- max(abs(x))
  if (is.infinite(m)) {
    has_pos <- any(x == Inf)
    has_neg <- any(x == -Inf)
    return(list(s = if (has_pos && has_neg) NaN else if (has_pos) Inf else -Inf, k = 0L))
  }
  if (m == 0) return(list(s = 0, k = 0L))
  mx <- .ceil_log2_len(n)
  cm <- .ceil_log2_raw(m)
  if (mx + cm > 1022L) {  # rescale trigger (8.1)
    r <- .xsum_inner(x * .P2_M64)
    return(list(s = r$s * .P2_64, k = r$k))
  }
  .xsum_extract(x, mx, m, cm)
}

# Correctly rounded exact sum of the doubles x.
.xsum <- function(x) {
  if (is.null(x) || !(is.numeric(x) || is.logical(x))) {  # no factors, dates, text, complex or lists
    .internal_error(paste0(".xsum() needs real or logical numbers, got ", class(x)[1]))
  }
  r <- .xsum_inner(as.double(x))
  .xsum_state$passes <- r$k
  r$s
}

# ---------------------------------------------------------------------------------------------------------
# The other primitives (parity/PARITY.md 8.1 and 8.7.3). Internal: callers pass validated, finite data. Each
# sum is .xsum(), so the Python twins in _exact.py return the same bits.

# u = w * 2^(1-e), e the exponent of max|w|, so max u is in [1, 2) and unit weights are unchanged (H2). One
# multiply when 1 - e <= 1023, else two (2^1023, then the rest). All-zero weights stop with the existing
# user-facing message.
.scale_weights <- function(w) {
  w <- as.double(w)
  m <- if (length(w)) max(abs(w)) else 0
  if (is.na(m) || is.infinite(m)) {  # callers validate weights; as Python's _scale_weights()
    .internal_error(paste0(".scale_weights() needs finite weights, got max|w| = ", m))
  }
  if (!(m > 0)) stop("weights are all zero; at least one period must carry positive weight.", call. = FALSE)
  k <- 1L - .frexp_e(m)
  if (k <= 1023L) return(w * .P2_TABLE[k + 1075L])  # k in -1022..1023 here
  (w * .P2_1023) * .P2_TABLE[k - 1023L + 1075L]  # k - 1023 in 1..51
}

# mean(x) = S(x) / n, for n >= 1.
.xmean <- function(x) .xsum(x) / length(x)

# S(x * u) / su, with the elementwise products in IEEE double and su = S(u) computed once by the caller.
.xwmean <- function(x, u, su) .xsum(as.double(x) * as.double(u)) / su

# Sample variance, corrected two-pass (8.1): +Inf if S(d * d) is +Inf, else
# max(0, S(d * d) - S(d) * S(d) / n) / (n - 1), d = x - mean(x); n >= 2. The floor is written
# `v if v > 0 else 0.0` / `if (isTRUE(v > 0)) v else 0`, so in both languages a -0 or a NaN floors to +0.
.xvar <- function(x) {
  x <- as.double(x)
  n <- length(x)
  d <- x - .xmean(x)
  ss <- .xsum(d * d)
  if (ss == Inf) return(Inf)
  sd <- .xsum(d)
  v <- ss - (sd * sd) / n
  (if (isTRUE(v > 0)) v else 0) / (n - 1)
}

# Ascending sort; odd n: the middle element; even n: (x[h] + x[h+1]) / 2 in double; a zero is +0.
.xmedian <- function(x) {
  s <- sort(as.double(x), method = "radix")
  n <- length(s)
  h <- n %/% 2L
  v <- if (n %% 2L == 1L) s[h + 1L] else (s[h] + s[h + 1L]) / 2
  if (v == 0) 0 else v
}
