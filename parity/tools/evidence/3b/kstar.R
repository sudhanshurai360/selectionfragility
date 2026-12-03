source(file.path(.ev_dir, "gge.R"))
.ns <- 0L
kstar <- function(la, lb, w, S, search) {
  e <- .frexp_e(max(w)); u <- w * 2^(1 - e); T <- length(u)
  c <- u * (lb - la); M <- S(c)
  scale <- (S(abs(la)) / T + S(abs(lb)) / T) / 2; wscale <- S(u) / T
  if (M <= 0 || M / T <= (1e-12 * scale) * wscale) return(list(k = 0L, removed = integer(0)))
  o <- order(-c, method = "radix"); cs <- c[o]; P <- sum(cs > 0); tau <- ((1e-12 * scale) * T) * wscale
  R <- function(j) { .ns <<- .ns + 1L; S(cs[(j + 1L):T][seq_len(T - j)]) }   # c without its first j
  if (search == "bisect") { lo <- 1L; hi <- P } else {
    est <- rev(cumsum(rev(cs)))                       # est[j + 1] ~ R_j; hint only
    j0 <- which(est[2:(P + 1L)] <= tau)[1]; if (is.na(j0)) j0 <- P
    if (R(j0) <= tau) { hi <- j0; lo <- 1L; step <- 1L
      while (hi > 1L) { cand <- max(1L, hi - step); if (R(cand) <= tau) { hi <- cand; step <- step * 2L } else { lo <- cand + 1L; break } }
    } else { lo <- j0 + 1L; hi <- P; step <- 1L
      while (lo < P) { cand <- min(P, lo + step - 1L); if (R(cand) <= tau) { hi <- cand; break }; lo <- cand + 1L; step <- step * 2L } }
  }
  while (lo < hi) { mid <- (lo + hi) %/% 2L; if (R(mid) <= tau) hi <- mid else lo <- mid + 1L }
  list(k = lo, removed = o[seq_len(lo)])
}
