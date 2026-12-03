# Reduction scanner (parity/PARITY.md 8.7.5, "Reduction scanner"; 8.1 "Banned built-ins"; 8.2 sites).
#
# Starting from every export and S3 method registered in parity/tools/sites.json with r = true (skipping
# entries flagged `unchanged`, stopping at phase-4 code), this test walks the calls of the namespace's
# functions (formals, default arguments and bodies, anonymous functions included) and fails on any float
# reduction, scan or matrix product that is not an exact primitive, a core, or an exemption listed below as a
# parsed call compared with identical() (so a deparse format change cannot turn the test red). The exemption
# and allow lists ARE the documentation: read them to see every reduction outside S, and why it is exact.
#
# How a call is resolved inside a scanned function f:
# - `name(...)`: a function defined inside f (scanned in place, as part of f); a namespace function (an edge
#   of the graph); otherwise the function R's lookup from the namespace finds (imports, base, search path),
#   qualified by its package ("base::sum", "stats::qt") and checked against the lists. A formal or local
#   variable called as a function is a call through a variable, which fails.
# - `pkg::name(...)` / `pkg:::name(...)`: qualified the same way (selectionfragility:: is an edge).
# - any other callee (`x$f(...)`, `fs[[1]](...)`, `f()(...)`, `(function(x) x)(1)`): fails.
# Also failing: `^` (8.1: squares are d * d; R never uses ^ for powers of two), references to banned
# functions even when not called (`vapply(x, mean, 0)`), banned names given as strings to `get`, `do.call`,
# `match.fun` or the apply family, `get`/`mget`/`do.call`/`match.fun` with a non-literal name, and
# `x <- x + ...` / `x <- x - ...` inside a for / while / repeat loop (or through `<<-`). Every finding not listed in
# RS_EXEMPT fails, and every RS_EXEMPT entry must still match something (no stale entries).
#
# Known blind spots: S3 dispatch is not followed from a generic call (every S3 method is a registry starting
# point instead); load-time code is scanned from the R/ sources when they are present (not under R CMD
# check); values computed outside the package and passed in are not seen.

rs_registry <- testthat::test_path("..", "..", "parity", "tools", "sites.json")

# -----------------------------------------------------------------------------------------------------------
# Where the walk stops (8.2 "Not changed": the bootstrap and MCS engine are phase 4).
RS_PHASE4_STOP <- c(
  identified = "phase 4 (MCS)",
  mcs_size = "phase 4 (MCS)",
  mcs = "phase 4 (MCS)",
  model_confidence_set = "phase 4 (MCS)",
  exchangeable_benchmark = "phase 4 (percentiles of a simulated null)",
  .run_mcs_arch = "phase 4 (MCS engine; the MCS package)"
)

# Banned (8.1's list, widened to every float reduction, scan or matrix product base and stats offer).
RS_BANNED <- c(
  "sum", "mean", "weighted.mean", "var", "sd", "median", "colMeans", "rowSums", "cumsum", "%*%", "crossprod",
  "colSums", "rowMeans", ".colSums", ".rowSums", ".colMeans", ".rowMeans", "rowsum", "tcrossprod", "prod",
  "cumprod", "Reduce", "quantile", "mean.default", "median.default", "cov", "cor", "cov.wt", "fft", "filter",
  "convolve", "ave", "aggregate", "tapply", "fivenum", "IQR", "mad", "drop1", "outer", "%o%", "kronecker",
  "rowsum.default", "cor.test", "density", "ecdf", "integrate", "optimize", "uniroot", "^"
)

# Every external function a scanned function may call, by package. Kept to what the reached code uses today;
# adding a name is a reviewed change.
RS_ALLOW <- c(
  paste0("base::", c(
    # syntax, control and conditions
    "{", "(", "if", "for", "while", "repeat", "break", "next", "return", "<-", "=", "<<-", "[", "[[", "$",
    "invisible", "stop", "warning", "tryCatch", "withCallingHandlers", "invokeRestart", "conditionMessage",
    "suppressWarnings", "on.exit", "local", "inherits", "structure", "class",
    # elementwise arithmetic, comparisons and logic (no reduction)
    "+", "-", "*", "/", "%/%", "%%", "==", "!=", "<", ">", "<=", ">=", "!", "&", "|", "&&", "||", ":",
    "abs", "sqrt", "floor", "ceiling", "trunc", "round", "log2", "bitwAnd", "ifelse",
    # order statistics (max / min also as apply's FUN)
    "max", "min", "pmax", "sort", "order", "rev", "which", "which.max",
    # constructors, conversions and shape
    "c", "list", "numeric", "integer", "logical", "character", "vector", "matrix", "data.frame", "rep",
    "seq", "seq.int", "seq_len", "seq_along", "as.double", "as.numeric", "as.integer", "as.character",
    "unlist", "unname", "names", "colnames", "cbind", "rbind", "length", "dim", "nrow", "ncol", "levels",
    "table", "new.env", "emptyenv", "assign", "exists", "get", "rm",
    # higher-order (the FUN argument is scanned: a banned symbol or string there fails)
    "do.call", "lapply", "sapply", "vapply", "Filter", "apply", "sweep",
    # predicates and set operations
    "identical", "isTRUE", "isFALSE", "all", "any", "anyNA", "anyDuplicated", "duplicated", "unique",
    "is.na", "is.nan", "is.finite", "is.infinite", "is.null", "is.numeric", "is.logical", "is.character",
    "is.list", "is.data.frame", "is.factor", "%in%", "setdiff", "setequal",
    # strings
    "paste", "paste0", "sprintf", "format", "deparse", "grepl", "encodeString",
    # RNG
    "sample", "sample.int", "set.seed", "RNGkind"
  )),
  # stats: names and the t quantile
  "stats::setNames", "stats::qt"
)

# Exemptions: exact parsed calls per scanned function, each with its reason. Compared with identical().
RS_INT_COUNT <- "integer count of logicals (8.2 'Exact already')"
RS_EXEMPT <- list(
  # --- the exact primitive S itself (8.1, 8.7.1) ---
  .xsum_extract = list(
    list(quote(sum(q)), "8.1: each pass's extracted q sums exactly in any order and accumulation width"),
    list(quote(p <- p - q), "8.1: the extraction loop's remainder (exact: q is p's high part on sigma's grid)")
  ),
  .msum = list(
    list(quote(i <- i + 1L), "CPython's msum: integer partial index"),
    list(quote(n <- n - 1L), "CPython's msum: integer partial count")
  ),
  .frexp_e_raw = list(
    list(quote(e <- e + 1L), "integer exponent correction"),
    list(quote(e <- e - 1L), "integer exponent correction")
  ),
  # --- the k* search (8.1 B1): the hint only brackets the exact search ---
  .kstar_search = list(
    list(quote(cumsum(rev(cs))), "8.7.5: the k* hint; every remainder used is verified by S")
  ),
  .kstar_from = list(
    list(quote(sum(cs > 0)), paste0(RS_INT_COUNT, ": P, the number of positive contributions"))
  ),
  # --- the default block length (not a reduction; rounded to an integer) ---
  winner_stability = list(
    list(quote(T^(1/3)), "8.7.5: the default block length round(T^(1/3))"),
    list(quote(counts[winner] <- counts[winner] + 1L), "integer bootstrap win tally")
  ),
  # --- S21's cor: specified with its D item (8.2 'Not changed') ---
  resolution_report = list(
    list(quote(stats::cor(ww, resid2)), "8.2: S21's cor is specified with its D item (excluded until then)")
  ),
  # --- handler wrapper: the handlers are function literals at each call site, scanned there ---
  .unless_internal = list(
    list(quote(handler(e)), "calls the tryCatch handler literal passed by report() / compare(), scanned there")
  ),
  # --- integer counts of logicals (8.1 'Integer counts of booleans are exempt') ---
  per_period_winner = list(
    list(quote(colSums(is_min)), paste0(RS_INT_COUNT, ": models at the per-period minimum")),
    list(quote(rowSums(is_unique_min)), paste0(RS_INT_COUNT, ": strict per-period wins"))
  ),
  .strict_win_counts = list(
    list(quote(colSums(is_min)), paste0(RS_INT_COUNT, ": models at the per-period minimum")),
    list(quote(rowSums(unique_min)), paste0(RS_INT_COUNT, ": strict per-period wins"))
  ),
  condorcet_winner = list(
    list(quote(sum(M[[a]] < M[[b]])), paste0(RS_INT_COUNT, ": pairwise period wins")),
    list(quote(sum(M[[b]] < M[[a]])), paste0(RS_INT_COUNT, ": pairwise period wins"))
  ),
  condorcet_status = list(
    list(quote(sum(M[[x]] < M[[y]])), paste0(RS_INT_COUNT, ": pairwise period wins")),
    list(quote(sum(M[[y]] < M[[x]])), paste0(RS_INT_COUNT, ": pairwise period wins")),
    list(quote(indeg[y] <- indeg[y] + 1L), "integer in-degree (topological sort)"),
    list(quote(indeg[v] <- indeg[v] - 1L), "integer in-degree (topological sort)"),
    list(quote(ordered <- ordered + 1L), "integer counter (topological sort)")
  ),
  report = list(
    list(quote(sum(padded == padded[m])), paste0(RS_INT_COUNT, ": label collisions"))
  ),
  compare = list(
    list(quote(sum(is_new)), paste0(RS_INT_COUNT, ": newly added periods"))
  ),
  selection_regret = list(
    list(quote(sum(wv > 0)), paste0(RS_INT_COUNT, ": periods with positive weight"))
  ),
  .churn_base_rate = list(
    list(quote(changes <- changes + 1L), "integer counter of winner changes")
  ),
  .disambiguate_labels = list(
    list(quote(seen_map[[txt]] <- (seen_map[[txt]] %||% 0L) + 1L), "integer occurrence counter of a label")
  ),
  pivot_agreement = list(
    list(quote(valid <- valid + 1L), "integer counter of valid resamples"),
    list(quote(agree <- agree + 1L), "integer counter of agreeing resamples")
  ),
  .prop22_threshold = list(
    list(quote(k <- k + 1), "integer-valued search over k")
  )
)

# -----------------------------------------------------------------------------------------------------------
rs_is_empty <- function(x) is.symbol(x) && !nzchar(as.character(x))

rs_root_symbol <- function(lhs) {
  while (is.call(lhs)) lhs <- lhs[[2L]]
  if (is.symbol(lhs)) as.character(lhs) else if (is.character(lhs)) lhs else NA_character_
}

# Names bound inside fn: formals (its own and those of functions defined in it), assignment targets and loop
# variables; and the names bound to function literals (defined in place, so scanned as part of fn).
rs_locals <- function(fn) {
  vars <- names(formals(fn))
  local_fns <- character(0)
  visit <- function(e) {
    if (!is.call(e)) return(invisible())
    h <- e[[1L]]
    if (is.symbol(h)) {
      hs <- as.character(h)
      if (hs %in% c("<-", "=", "<<-") && length(e) == 3L) {
        nm <- rs_root_symbol(e[[2L]])
        if (!is.na(nm)) {
          if (is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("function"))) local_fns <<- c(local_fns, nm)
          else vars <<- c(vars, nm)
        }
      } else if (hs == "for") {
        vars <<- c(vars, as.character(e[[2L]]))
      } else if (hs == "function") {
        vars <<- c(vars, names(e[[2L]]))
      }
    }
    for (i in seq_along(e)) if (!rs_is_empty(e[[i]]) && is.call(e[[i]])) visit(e[[i]])
    invisible()
  }
  fl <- formals(fn)
  for (i in seq_along(fl)) if (!rs_is_empty(fl[[i]]) && is.call(fl[[i]])) visit(fl[[i]])
  visit(body(fn))
  list(vars = setdiff(unique(vars), local_fns), fns = unique(local_fns))
}

# The package a function value belongs to ("base" for primitives).
rs_pkg_of <- function(f) {
  env <- environment(f)
  if (is.null(env)) return("base")
  nm <- environmentName(env)
  if (identical(nm, "R_GlobalEnv") || !nzchar(nm)) "?" else nm
}

rs_scanner <- function(ns) {
  st <- new.env(parent = emptyenv())
  st$findings <- character(0)
  st$used <- character(0)
  st$reached <- character(0)
  st$stopped <- character(0)
  st$skipped <- character(0)

  flag <- function(fname, kind, e) {
    for (i in seq_along(RS_EXEMPT[[fname]])) {
      if (identical(RS_EXEMPT[[fname]][[i]][[1L]], e)) {
        st$used <- c(st$used, paste(fname, i))
        return(invisible())
      }
    }
    st$findings <- c(st$findings, sprintf("  %s: %s\n      call: %s", fname, kind,
                                          paste(deparse(e, width.cutoff = 200L), collapse = " ")))
    invisible()
  }

  # ("pkg", name) | ("ext", "pkg::name") | ("local_fn") | ("var") | ("unknown")
  resolve <- function(name, loc) {
    if (name %in% loc$fns) return(c("local_fn", name))
    if (name %in% loc$vars) return(c("var", name))
    if (exists(name, envir = ns, inherits = FALSE) && is.function(get(name, envir = ns, inherits = FALSE))) {
      return(c("pkg", name))
    }
    f <- get0(name, envir = ns, mode = "function")
    if (is.null(f)) return(c("unknown", name))
    c("ext", paste0(rs_pkg_of(f), "::", name))
  }

  check_ext <- function(fname, qual, e, called) {
    nm <- sub("^[^:]+:::?", "", qual)
    if (nm %in% RS_BANNED) flag(fname, paste(if (called) "banned reduction" else "reference to banned", qual), e)
    else if (called && !(qual %in% RS_ALLOW)) flag(fname, paste("external call not on RS_ALLOW:", qual), e)
  }

  # String arguments naming a banned function (get("sum"), do.call("mean", ...), sapply(x, "sd")).
  check_strings <- function(fname, hs, e) {
    if (!(hs %in% c("get", "get0", "mget", "do.call", "match.fun", "lapply", "sapply", "vapply", "Map",
                    "mapply", "Filter", "apply", "tapply", "outer", "Reduce", "exists"))) return(character(0))
    args <- as.list(e)[-1L]
    if (hs %in% c("get", "get0", "mget", "do.call", "match.fun", "exists")) {
      a <- args[[1L]]
      if (!(is.character(a) || is.symbol(a))) flag(fname, paste(hs, "with a non-literal name"), e)
    }
    for (a in args) if (is.character(a) && any(a %in% RS_BANNED)) flag(fname, paste(hs, "of a banned name"), e)
    # a namespace function named by a string (do.call(".helper", ...)) is an edge of the graph
    found <- character(0)
    for (a in args) {
      if (is.character(a) && length(a) == 1L && exists(a, envir = ns, inherits = FALSE) &&
          is.function(get(a, envir = ns, inherits = FALSE))) found <- c(found, a)
    }
    found
  }

  walk <- function(e, fname, loc, in_loop, edges) {
    if (is.symbol(e)) {
      nm <- as.character(e)
      if (!nzchar(nm)) return(edges)
      r <- resolve(nm, loc)
      if (r[1L] == "pkg") edges <- c(edges, r[2L])
      else if (r[1L] == "ext") check_ext(fname, r[2L], e, called = FALSE)
      return(edges)
    }
    if (!is.call(e)) return(edges)
    h <- e[[1L]]
    hs <- if (is.symbol(h)) as.character(h) else ""
    skip_args <- integer(0)
    if (hs == "function") {
      fl <- as.list(e[[2L]])
      for (i in seq_along(fl)) if (!rs_is_empty(fl[[i]])) edges <- walk(fl[[i]], fname, loc, FALSE, edges)
      return(walk(e[[3L]], fname, loc, FALSE, edges))
    }
    if (is.symbol(h)) {
      r <- resolve(hs, loc)
      if (r[1L] == "pkg") edges <- c(edges, r[2L])
      else if (r[1L] == "ext") check_ext(fname, r[2L], e, called = TRUE)
      else if (r[1L] == "var") flag(fname, paste0("call through a variable (", hs, ")"), e)
      else if (r[1L] == "unknown") flag(fname, paste0("call of an unknown function (", hs, ")"), e)
      if (hs %in% c("$", "@")) skip_args <- 3L
      if (hs == "for") skip_args <- 2L
      edges <- c(edges, check_strings(fname, hs, e))
      if (hs %in% c("<-", "=", "<<-") && length(e) == 3L) {
        rhs <- e[[3L]]
        accum <- is.call(rhs) && (identical(rhs[[1L]], as.name("+")) || identical(rhs[[1L]], as.name("-"))) &&
          rs_root_symbol(e[[2L]]) %in% all.names(rhs)
        if (accum && in_loop) flag(fname, "accumulation inside a loop", e)
        else if (accum && hs == "<<-") flag(fname, "accumulation through <<-", e)
      }
    } else if (is.call(h) && (identical(h[[1L]], as.name("::")) || identical(h[[1L]], as.name(":::")))) {
      pkg <- as.character(h[[2L]])
      nm <- as.character(h[[3L]])
      if (pkg == "selectionfragility") edges <- c(edges, nm)
      else check_ext(fname, paste0(pkg, "::", nm), e, called = TRUE)
      skip_args <- 1L
    } else {
      flag(fname, "call through an expression or subscript", e)
    }
    inner_loop <- in_loop || hs %in% c("for", "while", "repeat")
    for (i in seq_along(e)) {
      if (i %in% skip_args || rs_is_empty(e[[i]])) next
      if (i == 1L && is.symbol(e[[1L]])) next
      edges <- walk(e[[i]], fname, loc, inner_loop, edges)
    }
    edges
  }

  scan_fn <- function(fname) {
    fn <- get(fname, envir = ns, inherits = FALSE)
    loc <- rs_locals(fn)
    edges <- character(0)
    fl <- formals(fn)
    for (i in seq_along(fl)) if (!rs_is_empty(fl[[i]])) edges <- walk(fl[[i]], fname, loc, FALSE, edges)
    unique(walk(body(fn), fname, loc, FALSE, edges))
  }

  scan_toplevel <- function(rdir) {
    # Load-time code (not function definitions), from the sources when they are present.
    for (f in sort(list.files(rdir, pattern = "[.][Rr]$", full.names = TRUE))) {
      for (e in as.list(parse(f, keep.source = FALSE))) {
        if (is.call(e) && as.character(e[[1L]])[1L] %in% c("<-", "=") && is.call(e[[3L]]) &&
            identical(e[[3L]][[1L]], as.name("function"))) next
        fake <- eval(call("function", NULL, e))
        walk(e, paste0("<load-time ", basename(f), ">"), rs_locals(fake), FALSE, character(0))
      }
    }
  }

  run <- function(starts, rdir) {
    todo <- starts
    while (length(todo)) {
      fname <- todo[1L]
      todo <- todo[-1L]
      if (fname %in% c(st$reached, st$stopped)) next
      if (fname %in% names(RS_PHASE4_STOP)) {
        st$stopped <- c(st$stopped, fname)
        next
      }
      st$reached <- c(st$reached, fname)
      todo <- c(todo, scan_fn(fname))
    }
    if (dir.exists(rdir)) scan_toplevel(rdir)
    st
  }
  run
}

rs_scan <- function() {
  ns <- asNamespace("selectionfragility")
  fns <- jsonlite::fromJSON(rs_registry, simplifyVector = FALSE)$functions
  starts <- character(0)
  skipped <- character(0)
  for (name in sort(names(fns))) {
    e <- fns[[name]]
    if (!isTRUE(e$r)) next
    if (isTRUE(e$unchanged)) {
      skipped <- c(skipped, name)
      next
    }
    if (isTRUE(e$phase4) && !(name %in% names(RS_PHASE4_STOP))) {
      stop("phase-4 export ", name, " is missing from RS_PHASE4_STOP")
    }
    if (!(exists(name, envir = ns, inherits = FALSE))) stop("registry entry ", name, " is not in the namespace")
    starts <- c(starts, name)
  }
  st <- rs_scanner(ns)(starts, testthat::test_path("..", "..", "R"))
  st$skipped <- skipped
  st
}

test_that("no unexempted float reduction is reachable from the exports (PARITY.md 8.1, 8.7.5)", {
  skip_if_not(file.exists(rs_registry), "parity tools not present")
  st <- rs_scan()
  msg <- paste0(
    length(st$findings), " float reduction(s) or unlisted call(s) outside the exact primitives, in ",
    length(st$reached), " reached functions:\n", paste(sort(unique(st$findings)), collapse = "\n"),
    "\nUse the exact primitives (.xsum, .xmean, .xwmean, .xvar, .xmedian), or, for an exact call, add the ",
    "parsed call with a reason to RS_EXEMPT (or the name to RS_ALLOW) in this file."
  )
  expect(length(st$findings) == 0L, msg)
})

test_that("every exemption still matches reached code", {
  skip_if_not(file.exists(rs_registry), "parity tools not present")
  st <- rs_scan()
  listed <- unlist(lapply(names(RS_EXEMPT), function(f) paste(f, seq_along(RS_EXEMPT[[f]]))))
  stale <- setdiff(listed, st$used)
  stale_txt <- vapply(stale, function(s) {
    p <- strsplit(s, " ", fixed = TRUE)[[1L]]
    paste0("  ", p[1L], ": ", paste(deparse(RS_EXEMPT[[p[1L]]][[as.integer(p[2L])]][[1L]]), collapse = " "))
  }, character(1))
  expect(length(stale) == 0L,
         paste0("RS_EXEMPT entries that no longer match any reached code (remove them):\n",
                paste(stale_txt, collapse = "\n")))
})

test_that("the walk reaches the primitives and cores, and stops at phase 4", {
  skip_if_not(file.exists(rs_registry), "parity tools not present")
  st <- rs_scan()
  must <- c(".xsum", ".xmean", ".xwmean", ".xvar", ".xmedian", ".scale_weights", ".frexp_e", ".frexp_e_raw",
            ".ceil_log2_raw", ".msum", ".xsum_extract", ".pooled_winner_core", ".breakdown_number_core",
            ".decision_breakdown_core", ".kstar_search", ".kstar_from", ".champ_opp_contributions_core",
            ".eff_count")
  expect(length(setdiff(must, st$reached)) == 0L,
         paste("the walk from the exports no longer reaches:", paste(setdiff(must, st$reached), collapse = ", ")))
  expect_true(length(st$stopped) > 0L)
  message("reduction scanner: ", length(st$reached), " functions reached; stopped at ",
          paste(sort(st$stopped), collapse = ", "), "; not scanned (unchanged): ",
          paste(st$skipped, collapse = ", "))
})
