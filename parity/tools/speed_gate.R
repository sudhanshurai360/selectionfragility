#!/usr/bin/env Rscript
# Speed gates for the R package (parity/PARITY.md 8.7.6). This script is the full definition of the
# gates: data, call inputs, repeat counts, timers, limits and the results check all live here.
#
# Usage:
#   Rscript speed_gate.R <baseline_dir> <candidate_dir> [--report-only] [--gates G0,G1,...] [--quick]
#
# <baseline_dir> / <candidate_dir> are package roots (a `git archive` export of the baseline commit, a
# copy of the working tree for the candidate); each child process loads the package with
# devtools::load_all(<dir>) (never library()) and prints the path it loaded it from.
#
# Gate mode (default): six child processes alternate baseline, candidate, baseline, candidate, baseline,
# candidate. Each child builds the pinned data outside the timed region, muffles warnings, and times
# every selected call with differences of Sys.time() (never system.time / proc.time): one warm-up run,
# then the minimum of N = 7 runs, one run being r calls (r fixed below per gate/function/variant, so that
# one baseline run takes at least 10 ms) divided by r. Each side takes the minimum over its three
# processes; ratio = candidate / baseline. The candidate's results must match the baseline's (names, k,
# removed, stability, report text, booleans and other non-doubles exactly; doubles to 1e-12 relative). A
# gate fails when any of its calls exceeds its limit or its results differ. Failing gates get one rerun
# of the whole six-process alternation; a gate fails only if it fails both times (both are printed).
# Exit status 1 on any failure.
#
# G0 times .xsum where the loaded namespace has it and today's .fsum otherwise. In gate mode G0 requires
# baseline .fsum and candidate .xsum and fails otherwise; --report-only also prints same-function runs.
#
# --report-only: one process per side, no limits, results printed (marked same/differs) but not
# compared, exit 0. Also times the extras of 8.7.6 (leaderboard grid, selection_regret at G3, K = 10,
# T = 1e6 with G5's weights), selectable as X-grid, X-regret, X-1e6 in --gates.
#
# --quick: smoke tests only (r = 1, no warm-up, N = 1). Its times mean nothing; never use it for a gate.
#
# Self-test hook: SPEED_GATE_SELFTEST_DELAY=<seconds> makes every timed call in the CANDIDATE processes
# sleep that long (an artificial delay). Self-test: the baseline export as both sides with SPEED_GATE_SELFTEST=1
# passes G1-G6 without the delay and fails with it.

N_RUNS <- 7L              # minimum over N runs per process, after one warm-up run
N_RUNS_EXTRAS <- 3L       # report-only extras
REL_TOL <- 1e-12          # doubles in the results check
MIN_BASELINE_RUN_S <- 0.010
# G5's decay ratio, a hex literal (the double nearest 0.99; never typed as a decimal).
G5_RATIO <- 0x1.fae147ae147aep-1
stopifnot(sprintf("%a", G5_RATIO) == "0x1.fae147ae147aep-1")

ALL_GATES <- c("G0", "G1", "G2", "G3", "G4", "G5", "G6")
EXTRAS <- c("X-grid", "X-regret", "X-1e6")
EXACT_DOUBLE_KEYS <- c("stability", "winner_stability")  # "stability ... exactly" (8.7.6)

# 8.7.6: results must match; there is no list of accepted differences.

# The pinned baseline (8.7.6): the R/ sources of this commit, fingerprinted so a wrong baseline_dir (e.g.
# the candidate itself) is refused.
BASELINE_COMMIT <- "8e54944"
BASELINE_FINGERPRINT <- "3b30da3bdfcc7bde6c5231cd2a98153f"
baseline_fingerprint <- function(pkg_dir) {
  files <- sort(list.files(file.path(pkg_dir, "R"), pattern = "[.]R$"))
  if (!length(files)) return("no R/ sources")
  blob <- unlist(lapply(files, function(f) c(charToRaw(f), as.raw(0),
                                             readBin(file.path(pkg_dir, "R", f), "raw", 1e8), as.raw(0))))
  tf <- tempfile(); on.exit(unlink(tf)); writeBin(blob, tf)
  unname(tools::md5sum(tf))
}

UF <- "user-facing"
BB <- "building block"
LIMITS <- list(
  G0 = c(BB = 1.0),
  G1 = c(UF = 1.5, BB = 3.0),
  G2 = c(UF = 1.5, BB = 3.0),
  G3 = c(UF = 2.0, BB = 5.0),
  G4 = c(UF = 2.0, BB = 5.0),
  G6 = c(UF = 2.5)
)
G5_LIMITS <- c(winner_stability = 2.5, pivot_agreement = 2.0, decision_breakdown = 2.0,
               pooled_winner = 5.0, breakdown_number = 5.0)

# Repeat counts r per gate/variant/function: one baseline run (r calls) takes at least 10 ms on macOS
# arm64. Calibrated 2026-11-21 on 8e54944 from warm single-call times (min of 3): r ~ 20 ms /
# call time, r = 1 for calls of 10 ms or more. The script flags any baseline run under 10 ms.
REPEATS <- c(
  "G0/y200/sum" = 600, "G0/z200/sum" = 600, "G0/y60000/sum" = 4, "G0/z60000/sum" = 4,
  "G1/unweighted/pooled_winner" = 600, "G1/unweighted/breakdown_number" = 800,
  "G1/unweighted/winner_stability" = 1, "G1/unweighted/pivot_agreement" = 1,
  "G1/unweighted/resolution_report" = 4,
  "G2/unweighted/pooled_winner" = 400, "G2/unweighted/breakdown_number" = 400,
  "G2/unweighted/winner_stability" = 1, "G2/unweighted/pivot_agreement" = 1,
  "G2/unweighted/resolution_report" = 4, "G2/unweighted/fragility" = 1, "G2/unweighted/report" = 3,
  "G2/unweighted/compare" = 1,
  "G2/weighted/pooled_winner" = 400, "G2/weighted/breakdown_number" = 400,
  "G2/weighted/winner_stability" = 1, "G2/weighted/pivot_agreement" = 1,
  "G2/weighted/resolution_report" = 40, "G2/weighted/fragility" = 1, "G2/weighted/report" = 15,
  "G2/weighted/compare" = 1,
  "G3/unweighted/pooled_winner" = 50, "G3/unweighted/breakdown_number" = 30,
  "G3/unweighted/winner_stability" = 1, "G3/unweighted/pivot_agreement" = 1,
  "G3/unweighted/resolution_report" = 1,
  "G4/unweighted/pooled_winner" = 4, "G4/unweighted/breakdown_number" = 2,
  "G4/unweighted/winner_stability" = 1,
  "G5/decaying/pooled_winner" = 4, "G5/decaying/breakdown_number" = 3,
  "G5/decaying/winner_stability" = 1, "G5/decaying/pivot_agreement" = 1,
  "G5/decaying/decision_breakdown" = 1,
  "G6/T12/winner_stability" = 1, "G6/T12/pivot_agreement" = 1,
  "G6/T200/winner_stability" = 1, "G6/T200/pivot_agreement" = 1
)

# ------------------------------------------------------------------------------------------------------
# Pinned data (no RNG). All arithmetic in doubles (7919 * t overflows R integers at T = 1e6).
# ------------------------------------------------------------------------------------------------------

pinned_losses <- function(K, T) {
  # x[k, t] = 1 + k/100 + ((7919 t + 104729 k) mod 1009) / 1009 - 0.5, models m1..mK, t = 1..T
  t <- as.double(seq_len(T))
  L <- lapply(seq_len(K), function(k) {
    k <- as.double(k)
    1 + k / 100 + ((7919 * t + 104729 * k) %% 1009) / 1009 - 0.5
  })
  stats::setNames(L, paste0("m", seq_len(K)))
}

weighted_w <- function(T) {
  t <- as.double(seq_len(T))
  1 + (t %% 7) / 7  # w[t] = 1 + (t mod 7) / 7
}

decaying_w <- function(T) {
  # G5: w[T] = 1, w[t-1] = w[t] * r in an explicit loop (never cumprod, never ^)
  w <- numeric(T)
  w[T] <- 1
  if (T >= 2) for (i in T:2) w[i - 1L] <- w[i] * G5_RATIO
  w
}

g0_vector <- function(which, n) {
  t <- as.double(seq_len(n))
  if (which == "y") ((7919 * t) %% 1009) / 1009 - 0.5 else (((7919 * t) %% 61) - 30) / 10
}

# ------------------------------------------------------------------------------------------------------
# Child process
# ------------------------------------------------------------------------------------------------------

build_calls <- function(gate) {
  calls <- list()
  add <- function(variant, fn, thunk, meta = list()) {
    calls[[length(calls) + 1L]] <<- list(variant = variant, fn = fn, thunk = thunk, meta = meta)
  }
  panel <- function(L, w, T) loss_panel(L, weights = w, labels = seq_len(T))
  # names: fn -> n_boot (NA = the function's default)
  block <- function(variant, L, w, T, names) {
    force(L); force(w); force(T)
    for (fn in names(names)) {
      nb <- names[[fn]]
      local({
        fn <- fn; nb <- nb
        if (fn == "pooled_winner") {
          add(variant, fn, function() pooled_winner(L, w))
        } else if (fn == "breakdown_number") {
          # la = the pooled winner, lb = decision_breakdown's binding opponent of the variant's panel;
          # w = ones(T) when unweighted (breakdown_number refuses NULL).
          a <- pooled_winner(L, w)
          b <- decision_breakdown(L, w)$binding_opponent
          ww <- if (is.null(w)) rep(1, T) else w
          la <- L[[a]]; lb <- L[[b]]
          add(variant, fn, function() breakdown_number(la, lb, ww), list(pair = c(a, b)))
        } else if (fn == "winner_stability") {
          add(variant, fn, function() winner_stability(L, w = w, n_boot = nb))
        } else if (fn == "pivot_agreement") {
          if (is.na(nb)) add(variant, fn, function() pivot_agreement(L, w = w))
          else add(variant, fn, function() pivot_agreement(L, w = w, n_boot = nb))
        } else if (fn == "resolution_report") {
          P <- panel(L, w, T)
          add(variant, fn, function() resolution_report(P))
        } else if (fn == "report") {
          P <- panel(L, w, T)
          add(variant, fn, function() report(P))
        } else if (fn == "fragility") {
          add(variant, fn, function() fragility(L, w = w))
        } else if (fn == "compare") {
          n <- T - 10L
          prev <- panel(lapply(L, function(v) v[seq_len(n)]), if (is.null(w)) NULL else w[seq_len(n)], n)
          cur <- panel(L, w, T)
          add(variant, fn, function() compare(prev, cur))
        } else if (fn == "decision_breakdown") {
          add(variant, fn, function() decision_breakdown(L, w))
        } else if (fn == "selection_regret") {
          add(variant, fn, function() selection_regret(L, w = w))
        } else stop("unknown fn ", fn)
      })
    }
  }
  g1 <- list(pooled_winner = NA, breakdown_number = NA, winner_stability = 2000,
             pivot_agreement = NA, resolution_report = NA)
  if (gate == "G0") {
    ns <- asNamespace("selectionfragility")
    sum_name <- if (exists(".xsum", envir = ns, inherits = FALSE)) ".xsum" else ".fsum"
    f <- get(sum_name, envir = ns, inherits = FALSE)
    for (n in c(200L, 60000L)) for (which in c("y", "z")) local({
      x <- g0_vector(which, n)
      add(paste0(which, n), "sum", function() f(x), list(sum_fn = sum_name))
    })
  } else if (gate == "G1") {
    block("unweighted", pinned_losses(2, 12), NULL, 12L, g1)
  } else if (gate == "G2") {
    L <- pinned_losses(5, 200)
    nm <- c(g1, list(fragility = NA, report = NA, compare = NA))
    block("unweighted", L, NULL, 200L, nm)
    block("weighted", L, weighted_w(200), 200L, nm)
  } else if (gate == "G3") {
    block("unweighted", pinned_losses(10, 5000), NULL, 5000L,
          list(pooled_winner = NA, breakdown_number = NA, winner_stability = 200,
               pivot_agreement = NA, resolution_report = NA))
  } else if (gate == "G4") {
    block("unweighted", pinned_losses(10, 60000), NULL, 60000L,
          list(pooled_winner = NA, breakdown_number = NA, winner_stability = 50))
  } else if (gate == "G5") {
    block("decaying", pinned_losses(10, 60000), decaying_w(60000), 60000L,
          list(pooled_winner = NA, breakdown_number = NA, winner_stability = 50,
               pivot_agreement = 20, decision_breakdown = NA))
  } else if (gate == "G6") {
    for (T in c(12L, 200L)) block(paste0("T", T), pinned_losses(200, T), NULL, T,
                                  list(winner_stability = 200, pivot_agreement = NA))
  } else if (gate == "X-grid") {
    for (K in c(50L, 200L)) for (T in c(12L, 200L, 2000L, 5000L))
      block(paste0("K", K, "_T", T), pinned_losses(K, T), NULL, T,
            list(winner_stability = 200, pivot_agreement = 50))
  } else if (gate == "X-regret") {
    block("G3", pinned_losses(10, 5000), NULL, 5000L, list(selection_regret = NA))
  } else if (gate == "X-1e6") {
    T <- 1000000L
    block("K10_T1e6_decaying", pinned_losses(10, T), decaying_w(T), T, list(winner_stability = 10))
  } else stop("unknown gate ", gate)
  calls
}

# Results are compared with all their attributes (class, dim, levels, row.names, ...), at every level.
shape_result <- function(x) list(class = class(x), value = x)

child_main <- function(pkg_dir, side, idx, gates, quick, out_path) {
  pkg_dir <- normalizePath(pkg_dir)
  suppressMessages(suppressWarnings(devtools::load_all(pkg_dir, quiet = TRUE, export_all = TRUE,
                                                       helpers = FALSE)))
  loaded <- normalizePath(getNamespaceInfo("selectionfragility", "path"))
  cat(sprintf("  [%s %s] selectionfragility loaded from %s\n", side, idx, loaded))
  if (loaded != pkg_dir) stop("loaded ", loaded, ", not ", pkg_dir, ": refusing to time another copy")
  # Make the package's exports (and internals) visible to the thunks.
  env <- asNamespace("selectionfragility")
  delay <- as.numeric(Sys.getenv("SPEED_GATE_CHILD_DELAY", "0"))
  out <- list(side = side, loaded_from = loaded, calls = list())
  for (gate in gates) {
    n_runs <- if (startsWith(gate, "X-")) N_RUNS_EXTRAS else N_RUNS
    calls <- suppressWarnings(local({
      # Package functions (and .fsum/.xsum) resolve in the namespace; the script's pinned-data helpers sit
      # in a child environment so no package object can shadow them.
      helpers <- new.env(parent = env)
      for (nm in c("pinned_losses", "weighted_w", "decaying_w", "g0_vector", "G5_RATIO"))
        assign(nm, get(nm, envir = globalenv()), envir = helpers)
      bc <- build_calls
      environment(bc) <- helpers
      bc(gate)
    }))
    for (cl in calls) {
      key <- paste(gate, cl$variant, cl$fn, sep = "/")
      r <- if (quick || startsWith(gate, "X-")) 1L else as.integer(REPEATS[[key]])
      thunk <- cl$thunk
      if (delay > 0) {
        inner <- thunk
        thunk <- function() { Sys.sleep(delay); inner() }  # the self-test's artificial delay
      }
      res <- NULL
      best <- Inf
      suppressWarnings({
        if (!quick) for (i in seq_len(r)) res <- thunk()  # warm-up run (r calls)
        for (j in seq_len(if (quick) 1L else n_runs)) {
          t0 <- Sys.time()
          for (i in seq_len(r)) res <- thunk()
          el <- as.numeric(difftime(Sys.time(), t0, units = "secs")) / r
          if (el < best) best <- el
        }
      })
      out$calls[[length(out$calls) + 1L]] <- list(gate = gate, variant = cl$variant, fn = cl$fn, r = r,
                                                  time = best, run_time = best * r, meta = cl$meta,
                                                  result = shape_result(res))
    }
  }
  saveRDS(out, out_path)
}

# ------------------------------------------------------------------------------------------------------
# Parent
# ------------------------------------------------------------------------------------------------------

diff_results <- function(a, b, path = "") {
  key <- sub(".*[/@]", "", path)  # the last list element or attribute name
  p <- if (nzchar(path)) path else "/"
  if (is.null(a) || is.null(b)) return(if (identical(a, b)) character() else sprintf("%s: NULL mismatch", p))
  # Attributes (all but names) compare by name, in any order, with the same rules as values.
  aa <- attributes(a); ab <- attributes(b); aa$names <- NULL; ab$names <- NULL
  na <- sort(names(aa)); nb <- sort(names(ab))
  if (!identical(as.character(na), as.character(nb))) {
    return(sprintf("%s: attributes differ (%s vs %s)", p, paste(na, collapse = ","), paste(nb, collapse = ",")))
  }
  ad <- unlist(lapply(na, function(n) diff_results(aa[[n]], ab[[n]], paste0(path, "@", n))))
  if (length(ad)) return(ad)
  if (is.environment(a) || is.environment(b) || is.function(a) || is.function(b)) {
    return(if (identical(a, b)) character() else sprintf("%s: environment or function differs", p))
  }
  if (is.list(a) || is.list(b)) {
    if (!is.list(a) || !is.list(b)) return(sprintf("%s: list vs non-list", p))
    if (!identical(names(a), names(b))) return(sprintf("%s: names differ", p))
    if (length(a) != length(b)) return(sprintf("%s: length %d vs %d", p, length(a), length(b)))
    out <- character()
    for (i in seq_along(a)) {
      nm <- if (is.null(names(a))) as.character(i) else names(a)[i]
      out <- c(out, diff_results(a[[i]], b[[i]], paste0(path, "/", nm)))
    }
    return(out)
  }
  if (!identical(typeof(a), typeof(b))) return(sprintf("%s: type %s vs %s", p, typeof(a), typeof(b)))
  if (!identical(names(a), names(b))) return(sprintf("%s: element names differ", p))
  if (length(a) != length(b)) return(sprintf("%s: length %d vs %d", p, length(a), length(b)))
  if (is.double(a)) {
    if (!identical(is.na(a), is.na(b)) || !identical(is.nan(a), is.nan(b)))
      return(sprintf("%s: NA/NaN pattern differs", p))
    ok <- is.na(a) | a == b
    if (!(key %in% EXACT_DOUBLE_KEYS)) {
      ok <- ok | (is.finite(a) & is.finite(b) & abs(a - b) <= REL_TOL * pmax(abs(a), abs(b)))
    }
    if (all(ok)) return(character())
    i <- which(!ok)[1]
    return(sprintf("%s[%d]: %.17g vs %.17g%s", p, i, a[i], b[i],
                   if (key %in% EXACT_DOUBLE_KEYS) " (exact)" else ""))
  }
  if (identical(unname(a), unname(b))) character() else {
    sa <- paste(utils::head(a, 5), collapse = ","); sb <- paste(utils::head(b, 5), collapse = ",")
    sprintf("%s: %s vs %s", p, substr(sa, 1, 120), substr(sb, 1, 120))
  }
}

run_child <- function(script, pkg_dir, side, idx, gates, quick, delay) {
  out_path <- tempfile("speed_gate_", fileext = ".rds")
  rscript <- file.path(R.home("bin"), "Rscript")
  env <- paste0("SPEED_GATE_CHILD_DELAY=", if (side == "candidate") delay else 0)
  status <- system2(rscript, c("--vanilla", shQuote(script), "--child", shQuote(pkg_dir), side, idx,
                               paste(gates, collapse = ","), if (quick) "1" else "0", shQuote(out_path)),
                    env = env)
  if (!identical(as.integer(status), 0L)) stop("child process failed (", side, " ", idx, ")")
  res <- readRDS(out_path)
  unlink(out_path)
  res
}

alternate <- function(script, base, cand, gates, quick, delay, n_pairs) {
  runs <- list(baseline = list(), candidate = list())
  for (i in seq_len(n_pairs)) {
    runs$baseline[[i]] <- run_child(script, base, "baseline", i, gates, quick, delay)
    runs$candidate[[i]] <- run_child(script, cand, "candidate", i, gates, quick, delay)
  }
  runs
}

summarize <- function(runs) {
  tab <- list()
  for (side in c("baseline", "candidate")) {
    k_side <- if (side == "baseline") "base" else "cand"
    for (proc in runs[[side]]) for (c in proc$calls) {
      key <- paste(c$gate, c$variant, c$fn, sep = "/")
      e <- tab[[key]]
      if (is.null(e)) e <- list(gate = c$gate, variant = c$variant, fn = c$fn, r = c$r,
                                base = Inf, cand = Inf, base_run = Inf)
      e[[k_side]] <- min(e[[k_side]], c$time)
      if (k_side == "base") e$base_run <- min(e$base_run, c$run_time)
      if (is.null(e[[paste0(k_side, "_result")]])) {
        e[paste0(k_side, "_result")] <- list(c$result)
        e[[paste0(k_side, "_meta")]] <- c$meta
      } else {  # every process on a side must give the same results
        wd <- c(diff_results(e[[paste0(k_side, "_result")]], c$result),
                diff_results(e[[paste0(k_side, "_meta")]], c$meta))
        if (length(wd)) e$within_side <- c(e$within_side, paste(side, "processes differ:", wd))
      }
      tab[[key]] <- e
    }
  }
  tab
}

limit_for <- function(e) {
  if (e$gate == "G0") {
    right <- identical(e$base_meta$sum_fn, ".fsum") && identical(e$cand_meta$sum_fn, ".xsum")
    return(list(limit = 1.0, cls = BB, fns_ok = right,
                note = sprintf("%s vs %s%s", e$base_meta$sum_fn, e$cand_meta$sum_fn,
                               if (right) "" else "; G0 needs baseline .fsum and candidate .xsum: FAIL")))
  }
  if (e$gate == "G5") {
    return(list(limit = G5_LIMITS[[e$fn]],
                cls = if (e$fn %in% c("pooled_winner", "breakdown_number")) BB else UF, note = ""))
  }
  cls <- if (e$fn %in% c("pooled_winner", "breakdown_number")) BB
         else if (e$gate == "G2" && e$variant == "weighted" && e$fn %in% c("report", "resolution_report")) BB
         else UF
  list(limit = LIMITS[[e$gate]][[if (cls == UF) "UF" else "BB"]], cls = cls, note = "")
}

fmt_t <- function(s) sprintf("%10.3f ms", s * 1e3)

evaluate <- function(tab, quick) {
  failing <- character()
  gates <- unique(vapply(tab, function(e) e$gate, ""))
  for (g in gates) {
    gate_ok <- TRUE
    for (e in Filter(function(e) e$gate == g, tab)) {
      lim <- limit_for(e)
      ratio <- e$cand / e$base
      diffs <- diff_results(e$base_result, e$cand_result)
      bm <- e$base_meta; cm <- e$cand_meta; bm$sum_fn <- NULL; cm$sum_fn <- NULL
      md <- diff_results(bm, cm)
      diffs <- c(diffs, if (length(md)) paste0("meta", md), e$within_side)
      ok_time <- ratio <= lim$limit
      floor_ok <- quick || e$base_run >= MIN_BASELINE_RUN_S
      ok <- ok_time && floor_ok && length(diffs) == 0L && !isFALSE(lim$fns_ok)
      gate_ok <- gate_ok && ok
      flag <- if (!quick && e$base_run < MIN_BASELINE_RUN_S) "  [baseline run < 10 ms: raise r in REPEATS; counts as FAIL]" else ""
      lim_s <- sprintf("%.1f", lim$limit)
      cat(sprintf("%-3s %-11s %-19s r=%-5d base %s  cand %s  ratio %6.3f  limit %s (%s%s)  results %s  %s%s\n",
                  g, e$variant, e$fn, e$r, fmt_t(e$base), fmt_t(e$cand), ratio, lim_s, lim$cls,
                  if (nzchar(lim$note)) paste0("; ", lim$note) else "",
                  if (length(diffs)) "DIFFER" else "match", if (ok) "PASS" else "FAIL", flag))
      for (d in utils::head(diffs, 10)) cat("      result difference:", d, "\n")
    }
    cat(sprintf("%s: %s\n", g, if (gate_ok) "PASS" else "FAIL"))
    if (!gate_ok) failing <- c(failing, g)
  }
  failing
}

short <- function(x, n = 160) {
  s <- paste(deparse(x, width.cutoff = 500L), collapse = " ")
  if (nchar(s) > n) s <- sprintf("%s... [%d chars]", substr(s, 1, n), nchar(s))
  s
}

report_only <- function(tab) {
  for (e in tab) {
    same <- length(diff_results(e$base_result, e$cand_result)) == 0L
    note <- if (e$gate == "G0") sprintf("  (%s vs %s)", e$base_meta$sum_fn, e$cand_meta$sum_fn) else ""
    cat(sprintf("%-8s %-18s %-19s base %s  cand %s  ratio %6.3f  results %s%s\n", e$gate, e$variant, e$fn,
                fmt_t(e$base), fmt_t(e$cand), e$cand / e$base, if (same) "same" else "differ", note))
    cat("      baseline: ", short(e$base_result), "\n")
    if (!same) cat("      candidate:", short(e$cand_result), "\n")
  }
}

main <- function(args) {
  if (length(args) >= 1L && args[1] == "--child") {
    gates <- strsplit(args[5], ",", fixed = TRUE)[[1]]
    child_main(args[2], args[3], args[4], gates, args[6] == "1", args[7])
    return(0L)
  }
  flags <- c("--report-only", "--quick")
  report <- "--report-only" %in% args
  quick <- "--quick" %in% args
  gates_arg <- NULL
  if (sum(args == "--gates" | startsWith(args, "--gates=")) > 1L) { cat("--gates given more than once\n"); return(2L) }
  gi <- which(args == "--gates")
  if (length(gi)) {
    if (gi == length(args)) { cat("--gates needs a list\n"); return(2L) }
    gates_arg <- args[gi + 1L]
    args <- args[-c(gi, gi + 1L)]
  } else if (any(startsWith(args, "--gates="))) {
    gates_arg <- sub("^--gates=", "", args[startsWith(args, "--gates=")])
    args <- args[!startsWith(args, "--gates=")]
  }
  pos <- args[!(args %in% flags)]
  if (length(pos) != 2L || any(startsWith(pos, "--"))) {
    cat("usage: Rscript speed_gate.R <baseline_dir> <candidate_dir> [--report-only] [--gates G0,G1,...] [--quick]\n")
    return(2L)
  }
  base <- normalizePath(pos[1], mustWork = TRUE)
  cand <- normalizePath(pos[2], mustWork = TRUE)
  gates <- if (is.null(gates_arg)) c(ALL_GATES, if (report) EXTRAS) else trimws(strsplit(gates_arg, ",")[[1]])
  if (!length(gates)) { cat("no gates to run\n"); return(2L) }
  if (anyDuplicated(gates)) { cat("a gate is named twice in --gates\n"); return(2L) }
  pin <- baseline_fingerprint(base)
  if (!report && !identical(pin, BASELINE_FINGERPRINT)) {  # gates bind only against the pinned baseline
    cat(sprintf("baseline_dir is not the pinned baseline %s (fingerprint %s, expected %s); export it with `git archive %s`\n",
                BASELINE_COMMIT, pin, BASELINE_FINGERPRINT, BASELINE_COMMIT))
    return(2L)
  }
  if (!report && identical(baseline_fingerprint(cand), BASELINE_FINGERPRINT) &&
      !identical(Sys.getenv("SPEED_GATE_SELFTEST"), "1")) {
    cat("candidate_dir is the baseline itself; set SPEED_GATE_SELFTEST=1 for the self-test\n")
    return(2L)
  }
  bad <- setdiff(gates, c(ALL_GATES, EXTRAS))
  if (length(bad)) { cat("unknown gate(s):", bad, "\n"); return(2L) }
  if (!report && any(gates %in% EXTRAS)) { cat("X-* gates run only with --report-only\n"); return(2L) }
  delay_s <- Sys.getenv("SPEED_GATE_SELFTEST_DELAY", "0")
  delay <- suppressWarnings(as.numeric(if (nzchar(delay_s)) delay_s else "0"))
  if (!is.finite(delay) || delay < 0) { cat("SPEED_GATE_SELFTEST_DELAY must be a number of seconds\n"); return(2L) }
  script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
  cat(sprintf("speed_gate.R: baseline %s\n              candidate %s\n              gates %s%s%s\n",
              base, cand, paste(gates, collapse = ","),
              if (quick) "  [QUICK: smoke test, times meaningless]" else "",
              if (report) "  [REPORT-ONLY]" else ""))
  if (delay > 0) cat(sprintf("SELF-TEST: candidate processes sleep %g s in every timed call\n", delay))
  if (report) {
    report_only(summarize(alternate(script, base, cand, gates, quick, delay, 1L)))
    return(0L)
  }
  cat("Alternation 1 (old, new, old, new, old, new):\n")
  failing <- evaluate(summarize(alternate(script, base, cand, gates, quick, delay, 3L)), quick)
  failed <- if (quick) gates[gates %in% failing] else character()  # a smoke test only reports
  if (length(failing) && !quick) {  # a smoke test never reruns
    rerun <- gates[gates %in% failing]
    cat(sprintf("Rerun of the whole alternation for failing gate(s) %s:\n", paste(rerun, collapse = ",")))
    failing2 <- evaluate(summarize(alternate(script, base, cand, rerun, quick, delay, 3L)), quick)
    failed <- rerun[rerun %in% failing2]
    for (g in rerun) cat(sprintf("%s: first FAIL, rerun %s -> %s\n", g,
                                 if (g %in% failing2) "FAIL" else "PASS", if (g %in% failing2) "FAIL" else "PASS"))
  }
  if (quick) {
    cat(sprintf("RESULT: SMOKE TEST ONLY (no verdict; %s)\n",
                if (length(failed)) paste("would FAIL", paste(failed, collapse = ",")) else "ran end to end"))
    return(0L)
  }
  cat(sprintf("RESULT: %s\n", if (length(failed)) paste0("FAIL (", paste(failed, collapse = ","), ")") else "PASS"))
  if (length(failed)) 1L else 0L
}

quit(status = main(commandArgs(trailingOnly = TRUE)), save = "no")
