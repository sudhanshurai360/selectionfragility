# Cross-language parity: the contract's behaviour checks (parity/fixtures/behaviour.json; see
# parity/PARITY.md sections 3A-3F). Cases whose `known_failing` lists "r" are strict expected
# failures: once R meets the target the case fails here until the marker is removed from
# parity/tools/build_behaviour.py. The Python twin is tests/test_parity_behaviour.py. The parity
# folder is excluded from the CRAN build, so these tests skip there.

parity_dir <- normalizePath(file.path(testthat::test_path(), "..", "..", "parity"), mustWork = FALSE)
behaviour_file <- file.path(parity_dir, "fixtures", "behaviour.json")

.pb_spec <- if (file.exists(behaviour_file)) jsonlite::fromJSON(behaviour_file, simplifyVector = FALSE) else NULL

.pb_labels <- function(spec) {
  if (is.list(spec) && !is.null(spec[["$dates"]])) {
    return(as.Date(spec[["$dates"]][[1]]) + seq_len(spec[["$dates"]][[2]]) - 1L)
  }
  unlist(lapply(spec, .pb_resolve, tmp = NULL))
}

.pb_losses <- function(pid) lapply(.pb_spec$panels[[pid]]$losses, function(v) as.numeric(unlist(v)))

.pb_panel <- function(pid) {
  p <- .pb_spec$panels[[pid]]
  loss_panel(.pb_losses(pid),
             weights = if (!is.null(p$weights)) unlist(p$weights) else NULL,
             labels = if (!is.null(p$labels)) .pb_labels(p$labels) else NULL)
}

.pb_resolve <- function(x, tmp) {
  if (is.list(x) && !is.null(names(x)) && length(x) == 1 && startsWith(names(x), "$")) {
    key <- names(x); v <- x[[1]]
    return(switch(key,
      "$losses" = .pb_losses(v),
      "$panel" = .pb_panel(v),
      "$weights" = unlist(.pb_spec$panels[[v]]$weights),
      "$matrix" = do.call(cbind, .pb_losses(v)),
      "$ones" = rep(1, v),
      "$na" = NA,
      "$file" = {
        path <- file.path(tmp, paste0(v, ".json"))
        if (identical(v, "invalid_json")) writeLines("{not json", path)
        path
      },
      stop("unknown token ", key)))
  }
  if (is.list(x) && !is.null(names(x))) return(lapply(x, .pb_resolve, tmp = tmp))
  if (is.list(x)) {
    parts <- lapply(x, .pb_resolve, tmp = tmp)
    if (all(vapply(parts, function(p) is.atomic(p) && length(p) == 1, logical(1)))) return(unlist(parts))
    return(parts)
  }
  x
}

.pb_run <- function(case, extra = list()) {
  tmp <- tempfile("parity-"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE))
  args <- lapply(case$args, .pb_resolve, tmp = tmp)
  args[names(extra)] <- extra
  pos <- lapply(case$pos, .pb_resolve, tmp = tmp)
  fn <- get(case$fn, envir = asNamespace("selectionfragility"))
  warns <- character(0)
  out <- withCallingHandlers(
    tryCatch(list(value = do.call(fn, c(pos, args)), error = NULL),
             error = function(e) list(value = NULL, error = conditionMessage(e))),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  if (inherits(out$value, "selectionfragility_report")) out$value <- unclass(out$value)
  c(out, list(warnings = warns))
}

# Returns NULL if the case meets its target, else a description of the miss.
.pb_check <- function(case) {
  exp <- case$expect
  if (!is.null(exp$distinct_over_seeds)) {
    d <- exp$distinct_over_seeds; seen <- character(0)
    for (seed in unlist(d$seeds)) {
      r <- .pb_run(case, list(seed = seed))
      if (!is.null(r$error)) return(paste("error:", r$error))
      m <- regmatches(r$value, regexec(d$regex, r$value))[[1]]
      if (length(m) < 2) return(sprintf("pattern %s not in report (seed=%d)", d$regex, seed))
      seen <- union(seen, m[2])
    }
    return(if (length(seen) >= d$min_distinct) NULL else paste("only", paste(seen, collapse = ","), "across seeds"))
  }
  r <- .pb_run(case)
  if (!is.null(exp$error)) {
    if (is.null(r$error)) return("no error")
    missing <- Filter(function(ph) !grepl(ph, r$error, fixed = TRUE), unlist(exp$error))
    return(if (length(missing)) paste("error lacks", paste(missing, collapse = ", "), ":", substr(r$error, 1, 160)) else NULL)
  }
  if (!is.null(r$error)) return(paste("unexpected error:", substr(r$error, 1, 160)))
  if (!is.null(exp$no_error)) return(NULL)
  if (!is.null(exp$warning)) {
    return(if (any(grepl(exp$warning, r$warnings, fixed = TRUE))) NULL else paste("no warning containing", exp$warning))
  }
  if (!is.null(exp$report_contains)) {
    return(if (grepl(exp$report_contains, r$value, fixed = TRUE)) NULL else paste("report lacks", exp$report_contains))
  }
  if (!is.null(exp$report_lacks_line_starting)) {
    bad <- Filter(function(l) startsWith(l, exp$report_lacks_line_starting), strsplit(r$value, "\n")[[1]])
    return(if (length(bad)) paste("report has line(s)", paste(bad, collapse = " | ")) else NULL)
  }
  if (!is.null(exp$length)) return(if (length(r$value) == exp$length) NULL else paste("length", length(r$value)))
  value <- if (!is.null(exp$field)) r$value[[exp$field]] else r$value
  d <- sf_parity_compare(exp$value, value)
  if (length(d)) paste("value", paste(format(value), collapse = ","), "!=", paste(format(unlist(exp$value)), collapse = ",")) else NULL
}

test_that("every behaviour case meets the contract (or is a recorded, still-failing known gap)", {
  skip_if_not(file.exists(behaviour_file), "parity fixtures not present")
  skip_if_not_installed("digest")   # sf_env_skip_reason() records digest's version
  source(file.path(parity_dir, "tools", "sf_parity.R"), local = TRUE)
  env_reason <- sf_env_skip_reason(file.path(parity_dir, "fixtures", "env.json"))
  if (!is.null(env_reason)) skip(env_reason)   # exact only under the recorded R environment (PARITY.md section 6)
  environment(.pb_check) <- environment()
  expect_gt(length(.pb_spec$cases), 40)
  problems <- character(0)
  for (case in .pb_spec$cases) {
    miss <- .pb_check(case)
    known <- "r" %in% unlist(case$known_failing)
    if (known && is.null(miss)) {
      problems <- c(problems, sprintf("%s now passes in R: remove \"r\" from its known_failing", case$id))
    } else if (!known && !is.null(miss)) {
      problems <- c(problems, sprintf("%s (%s): %s", case$id, case$contract, miss))
    }
  }
  expect(length(problems) == 0, paste(problems, collapse = "\n"))
})
