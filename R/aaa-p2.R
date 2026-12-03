# Powers of two and internal errors for the exact-sum primitives (parity/PARITY.md 8.7.2).
#
# This file is collated first (its name sorts first), so the table below exists before any other file is
# sourced. R's `^` goes through the platform's pow(), which C does not require to be correctly rounded, so
# the package never computes 2^k with `^`: the table is built by exact doubling and halving (every step is
# exact in IEEE double with gradual underflow). It is read through .p2(), which checks its argument, except in
# the hot paths of R/exact.R, which index it directly where the exponent is proven in range. No top-level code
# in another file may call .p2().

.P2_TABLE <- local({
  tab <- numeric(2098L)  # entry k + 1075 holds 2^k, for k = -1074..1023
  v <- 1
  tab[1075L] <- v
  for (k in seq_len(1023L)) {
    v <- v * 2
    tab[k + 1075L] <- v
  }
  v <- 1
  for (k in seq_len(1074L)) {
    v <- v / 2
    tab[1075L - k] <- v
  }
  tab
})

# Signal a broken internal invariant (never used for user input). The message starts with the fixed text
# "selectionfragility internal error:" in both languages, and the condition has its own class so callers
# that catch ordinary errors can re-raise it.
# Wrap a tryCatch() `error =` handler so an internal error passes through a site that turns ordinary errors
# into output (report() and compare(); parity/PARITY.md 8.7.2). A separate
# `selectionfragility_internal_error =` handler cannot do this: tryCatch() nests one handler per class, so
# re-signalling from it would land in the same call's `error =` handler.
.unless_internal <- function(handler) {
  function(e) if (inherits(e, "selectionfragility_internal_error")) stop(e) else handler(e)
}

.internal_error <- function(msg) {
  stop(structure(
    class = c("selectionfragility_internal_error", "error", "condition"),
    list(message = paste0("selectionfragility internal error: ", msg), call = NULL)
  ))
}

# 2^k as an exact double, for a single whole number k in -1074..1023 (integer or double; no coercion).
.p2 <- function(k) {
  if (!is.numeric(k) || length(k) != 1L || is.na(k) || k != trunc(k) || k < -1074 || k > 1023) {
    .internal_error(paste0(".p2() needs a whole number in -1074..1023, got ", deparse(k)))
  }
  .P2_TABLE[k + 1075]
}

# Constants read once for the hot paths (the exponent helper, the rescale trigger and weight scaling).
.P2_1023 <- .P2_TABLE[1023L + 1075L]
.P2_64 <- .P2_TABLE[64L + 1075L]
.P2_M64 <- .P2_TABLE[-64L + 1075L]
