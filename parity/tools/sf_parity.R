# Shared parity logic for the R side: compute every non-random statistic for a panel, and compare
# two outputs with the tolerance rules in parity/PARITY.md. Used by the parity test
# (tests/testthat/test-parity-panels.R) and the audit tools in this folder. The Python twin is
# parity/tools/sf_parity.py; the two must stay equivalent.

sf_parity_rel_tol <- 1e-12          # agreed numbers, compared exactly to this bound (3b removed the
# pending items B1/B5/H17: the sums and the variance are now exact in both languages).
sf_parity_error_key <- "$error"     # marks an error outcome in compute(); no package output has this key
.sf_is_error <- function(x) is.list(x) && !is.null(names(x)) && sf_parity_error_key %in% names(x)

sf_parity_compute <- function(panel) {
  ns <- asNamespace("selectionfragility")
  f <- function(name) get(name, envir = ns)
  call <- function(expr) tryCatch(suppressWarnings(expr), error = function(e) stats::setNames(list(conditionMessage(e)), sf_parity_error_key))
  na_to_null <- function(x) if (is.null(x) || (length(x) == 1 && is.na(x) && !is.nan(x))) NULL else unname(x)
  models <- unlist(panel$models)
  L <- stats::setNames(lapply(models, function(m) as.numeric(unlist(panel$losses[[m]]))), models)
  w <- as.numeric(unlist(panel$weights))
  db <- call(f("decision_breakdown")(L, w, return_ties = TRUE))
  ppw <- call(f("per_period_winner")(L, return_ties = TRUE))
  sc <- call(f("surprise_concentration")(L))
  ec <- call(f(".edge_components")(L, w))
  list(
    pooled_winner = call(f("pooled_winner")(L, w)),
    per_period_winner = if (.sf_is_error(ppw)) ppw else list(winner = ppw$winner, tied = as.list(ppw$tied)),
    condorcet_winner = call(f("condorcet_winner")(L)),
    condorcet_status = call(f("condorcet_status")(L)),
    decision_breakdown = if (.sf_is_error(db)) db else list(k = db$k, opp = db$binding_opponent,
      removed0 = as.list(db$removed - 1L), ties = as.list(db$ties)),
    concentration_share = call(na_to_null(f("concentration_share")(L, w))),
    mde = call(f("minimum_detectable_edge")(L, w)),
    significance_boundary = call(f("significance_boundary")(L, w)),
    mcb_bound = call(f("mcb_bound")(L, w)),
    selection_regret = call(f("selection_regret")(L, w)),
    surprise = if (.sf_is_error(sc)) sc else list(sci = sc$sci, eff = sc$eff_surprising_periods,
      hardest0 = sc$hardest, dmax = na_to_null(sc$d_max_over_median)),
    certified_tied_subset = call(as.list(f("certified_tied_subset")(L, w))),
    edge = if (.sf_is_error(ec)) ec else call({
      oe <- (ec$mean_rival - ec$mean_champ) / f(".res_scale")(ec$mean_champ)
      list(champion = ec$champ, binding_rival = ec$rival, observed_edge = oe,
           resolved = isTRUE(oe >= f("significance_boundary")(L, w)))
    }),
    breakdown_vs_rivals = call({
      champ <- f("pooled_winner")(L, w)
      rv <- sort(setdiff(names(L), champ), method = "radix")
      out <- lapply(rv, function(m) { b <- f("breakdown_number")(L[[champ]], L[[m]], w); list(k = b$k, removed0 = as.list(b$removed - 1L)) })
      names(out) <- rv
      out
    }),
    prop22_on_kstar = call(na_to_null(f("prop22_certifies")(f("decision_breakdown")(L, w)$k, length(w)))),
    fragility_deterministic = call({
      fr <- f("fragility")(L, w, n_boot = 20)
      fr <- fr[setdiff(names(fr), c("winner_stability", "winner_freq", "screen", "fragile"))]
      fr$responsible <- as.list(fr$responsible)
      fr
    })
  )
}

.sf_norm <- function(x, unwrap = TRUE) {
  if (is.character(x) && length(x) == 1 && x %in% c("Inf", "-Inf", "NaN")) {
    return(switch(x, "Inf" = Inf, "-Inf" = -Inf, "NaN" = NaN))
  }
  if (unwrap && is.list(x) && is.null(names(x)) && length(x) == 1 && !is.list(x[[1]])) return(.sf_norm(x[[1]]))
  if (is.atomic(x) && length(x) == 1 && is.na(x) && !is.nan(x)) return(NULL)
  if (is.atomic(x) && length(x) > 1) return(as.list(x))
  if (is.atomic(x) && length(x) == 0) return(list())
  x
}

# Returns a list of differences, each list(path, kind, expected, actual). Mirrors compare() in
# sf_parity.py rule for rule: a named collection never equals an unnamed one; null (or a missing
# field) is not an empty list; a boolean equals only a boolean; text "0" is not the number 0.
sf_parity_compare <- function(expected, actual, path = "", in_list = FALSE) {
  out <- list()
  ee <- .sf_is_error(expected); ea <- .sf_is_error(actual)
  if (ee || ea) {
    if (ee != ea) out[[1]] <- list(path, "error-vs-value", expected, actual)
    return(out)
  }
  named <- function(x) is.list(x) && !is.null(names(x))
  if (named(expected) && named(actual)) {
    for (k in sort(union(names(expected), names(actual)), method = "radix")) {
      sub <- if (nzchar(path)) paste0(path, ".", k) else k
      ev <- if (k %in% names(expected)) expected[[which(names(expected) == k)[1]]] else NULL
      av <- if (k %in% names(actual)) actual[[which(names(actual) == k)[1]]] else NULL
      if ((k %in% names(expected)) != (k %in% names(actual))) {   # absent is not null (see sf_parity.py)
        out[[length(out) + 1]] <- list(sub, "missing-field", ev, av)
        next
      }
      out <- c(out, sf_parity_compare(ev, av, sub))
    }
    return(out)
  }
  e <- .sf_norm(expected, !in_list); a <- .sf_norm(actual, !in_list)
  if (named(e) != named(a)) return(list(list(path, "type", e, a)))
  if ((is.list(e) && !named(e)) || (is.list(a) && !named(a))) {
    if (is.null(e) || is.null(a)) return(list(list(path, "null-vs-value", e, a)))
    if (in_list && is.list(e) != is.list(a)) return(list(list(path, "type", e, a)))   # see sf_parity.py
    e <- if (is.list(e)) e else list(e)
    a <- if (is.list(a)) a else list(a)
    if (length(e) != length(a)) return(list(list(path, "length", e, a)))
    for (i in seq_along(e)) out <- c(out, sf_parity_compare(e[[i]], a[[i]], sprintf("%s[%d]", path, i - 1L), in_list = TRUE))
    return(out)
  }
  if (is.null(e) || is.null(a)) {
    return(if (is.null(e) && is.null(a)) list() else list(list(path, "null-vs-value", e, a)))
  }
  if (is.logical(e) || is.logical(a)) {
    if (!(is.logical(e) && is.logical(a))) return(list(list(path, "type", e, a)))
    return(if (identical(as.logical(e), as.logical(a))) list() else list(list(path, "bool", e, a)))
  }
  if (is.numeric(e) && is.numeric(a)) {
    e <- as.numeric(e); a <- as.numeric(a)
    if ((is.nan(e) && is.nan(a)) || identical(e, a) || isTRUE(e == a)) return(list())
    if (is.finite(e) && is.finite(a) && abs(e - a) <= sf_parity_rel_tol * max(abs(e), abs(a)) + 1e-300) {
      return(list())
    }
    return(list(list(path, "number", e, a)))
  }
  if (is.character(e) != is.character(a)) return(list(list(path, "value", e, a)))
  if (identical(as.character(e), as.character(a))) list() else list(list(path, "value", e, a))
}

# ------------------------------------------------------------------------------- build environment
# Twin of the build-environment section of sf_parity.py: fixtures/env.json records, under "r", the R
# environment the fixtures were built with; the R fixture tests run only under it (skipping with the
# reason otherwise) unless SF_PARITY_STRICT=1, which CI's parity jobs set.
sf_env_packages <- c("jsonlite", "MCS", "digest")

sf_r_env <- function() {
  v <- R.version
  c(list(R = paste(v$major, strsplit(v$minor, ".", fixed = TRUE)[[1]][1], sep = "."),
         machine = unname(Sys.info()[["machine"]])),
    stats::setNames(lapply(sf_env_packages, function(p) as.character(utils::packageVersion(p))), sf_env_packages))
}

`%or%` <- function(a, b) if (is.null(a)) b else a   # base R has %||% only from 4.4

sf_env_skip_reason <- function(env_file) {
  if (identical(Sys.getenv("SF_PARITY_STRICT"), "1")) return(NULL)
  if (!file.exists(env_file)) return("parity fixtures record no build environment (fixtures/env.json)")
  want <- jsonlite::fromJSON(env_file, simplifyVector = FALSE)$r
  if (is.null(want)) return("parity fixtures record no R build environment (fixtures/env.json)")
  have <- sf_r_env()
  keys <- sort(union(names(want), names(have)), method = "radix")
  diff <- Filter(function(k) !identical(as.character(want[[k]] %or% NA), as.character(have[[k]] %or% NA)), keys)
  if (!length(diff)) return(NULL)
  paste0("parity fixtures were built under another R environment: ",
         paste(vapply(diff, function(k) sprintf("%s %s (here %s)", k, want[[k]] %or% "none", have[[k]] %or% "none"), ""),
               collapse = ", "),
         "; install those versions on that architecture, or set SF_PARITY_STRICT=1")
}
