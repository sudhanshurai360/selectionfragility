# Shared call cases, R side: encode arguments (format 2, see ENCODING.md), decode them, call a
# function under its shared name, put the outcome in canonical form, and classify an outcome
# against a target. The Python twin is sf_cases.py; the two must apply identical rules.
# Requires sf_parity.R to be sourced first, and the jsonlite and digest packages.

for (.sf_pkg in c("jsonlite", "digest")) {   # fail at once and clearly, not mid-comparison
  if (!requireNamespace(.sf_pkg, quietly = TRUE)) stop("the parity tools need the ", .sf_pkg, " package")
}
rm(.sf_pkg)

`%||%` <- function(a, b) if (is.null(a)) b else a

sf_lang_only <- function(reason) structure(class = c("sf_lang_only", "error", "condition"),
                                           list(message = reason, call = NULL))

# ----------------------------------------------------------------------------------------- encode
.sf_enc1 <- function(v) {
  if (is.na(v) && !is.nan(v)) return(list(`$na` = TRUE))
  if (is.numeric(v) && is.nan(v)) return("NaN")
  if (is.numeric(v) && is.infinite(v)) return(if (v > 0) "Inf" else "-Inf")
  v
}
.sf_vtype <- function(x) {
  t <- typeof(x)
  if (t %in% c("double", "integer", "logical", "character")) t else stop(sf_lang_only(paste("vector of type", t)))
}

sf_enc <- function(x, top = TRUE) {
  if (is.null(x)) return(list(`$null` = TRUE))
  if (inherits(x, "loss_panel")) {
    return(list(`$panel` = list(losses = sf_enc(x$losses), weights = sf_enc(as.numeric(x$weights)),
                                labels = sf_enc(x$labels), labels_are_positional = isTRUE(x$labels_are_positional))))
  }
  if (is.factor(x)) stop(sf_lang_only("R factor"))
  if (top && is.atomic(x) && length(x) == 1 && is.na(x) && !is.nan(x)) {
    # A whole argument that is NA has no Python counterpart: Python's None means "use the default".
    stop(sf_lang_only("NA as a whole argument"))
  }
  if (inherits(x, "Date")) {
    return(list(`$dates` = lapply(format(x, "%Y-%m-%d"), function(s) if (is.na(s)) list(`$na` = TRUE) else s)))
  }
  if (inherits(x, "POSIXt")) {
    tz <- attr(x, "tzone")[1]
    if (is.null(tz) || !nzchar(tz)) tz <- Sys.timezone()
    vals <- format(x, "%Y-%m-%dT%H:%M:%S", tz = tz)
    return(list(`$datetimes` = list(values = lapply(vals, function(s) if (is.na(s)) list(`$na` = TRUE) else s), tz = tz)))
  }
  if (is.data.frame(x)) {
    auto <- .row_names_info(x) < 0
    return(list(`$frame` = list(columns = as.list(names(x)), data = lapply(unname(as.list(x)), sf_enc, top = FALSE),
                                index = if (auto) NULL else sf_enc(rownames(x), top = FALSE))))
  }
  if (is.matrix(x)) {
    if (!is.numeric(x)) stop(sf_lang_only(paste("matrix of type", typeof(x))))
    return(list(`$matrix` = list(nrow = nrow(x), ncol = ncol(x),
                                 columns = lapply(seq_len(ncol(x)), function(j) lapply(x[, j], .sf_enc1)),
                                 colnames = if (is.null(colnames(x))) NULL else as.list(colnames(x)))))
  }
  if (is.atomic(x)) {
    t <- .sf_vtype(x)
    if (!is.null(names(x))) {
      return(list(`$named` = list(type = t, names = as.list(names(x)), values = lapply(unname(x), .sf_enc1))))
    }
    if (length(x) == 1) return(.sf_enc1(x))
    return(list(`$vec` = list(type = t, values = lapply(x, .sf_enc1))))
  }
  if (is.list(x) && !is.object(x)) {
    nm <- names(x)
    if (is.null(nm)) return(list(`$ulist` = lapply(unname(x), sf_enc, top = FALSE)))
    if (anyNA(nm) || anyDuplicated(nm)) stop(sf_lang_only("list with duplicate or missing names"))
    return(list(`$list` = lapply(seq_along(x), function(i) list(nm[i], sf_enc(x[[i]], top = FALSE)))))
  }
  stop(sf_lang_only(paste("object of class", class(x)[1])))
}

# ----------------------------------------------------------------------------------------- decode
.sf_dscalar <- function(v) {
  if (is.list(v) && identical(names(v), "$na")) return(NA)
  if (identical(v, "NaN")) return(NaN)
  if (identical(v, "Inf")) return(Inf)
  if (identical(v, "-Inf")) return(-Inf)
  v
}
.sf_typed <- function(t, vals) {
  if (identical(t, "integer") && any(vapply(vals, function(v) is.numeric(v) && abs(v) > .Machine$integer.max, logical(1)))) {
    t <- "double"                     # beyond R's integer range: keep the value (Python's int is unbounded)
  }
  conv <- switch(t, double = as.double, integer = as.integer, logical = as.logical, character = as.character,
                 stop("unknown vector type ", t))
  na <- switch(t, double = NA_real_, integer = NA_integer_, logical = NA, character = NA_character_)
  vapply(vals, function(v) { v <- .sf_dscalar(v); if (length(v) == 1 && is.na(v) && !is.nan(v)) na else conv(v) },
         na, USE.NAMES = FALSE)
}

sf_dec <- function(x, tmp) {
  ns <- asNamespace("selectionfragility")
  if (!is.list(x)) return(.sf_dscalar(x))
  if (is.null(names(x))) stop("bare JSON array in encoded arguments (expected a $-token)")
  if (length(x) != 1 || !startsWith(names(x), "$")) stop("not an encoding token: ", paste(utils::head(names(x), 3), collapse = ", "))
  k <- names(x); v <- x[[1]]
  switch(k,
    "$null" = NULL,
    "$na" = { if (!isTRUE(v)) stop("$na must be true"); NA },
    "$vec" = .sf_typed(v$type, v$values),
    "$named" = { a <- .sf_typed(v$type, v$values); names(a) <- unlist(v$names); a },
    "$list" = {
      if (!is.null(names(v))) stop("$list must hold [name, value] pairs")
      out <- lapply(v, function(p) sf_dec(p[[2]], tmp))
      names(out) <- vapply(v, function(p) as.character(p[[1]]), character(1))
      out
    },
    "$ulist" = lapply(v, sf_dec, tmp = tmp),
    "$dates" = {
      s <- vapply(v, function(d) if (is.list(d)) NA_character_ else d, character(1))
      if (!all(is.na(s) | grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", s))) stop("invalid $dates value")
      as.Date(s, format = "%Y-%m-%d")
    },
    "$datetimes" = {
      s <- vapply(v$values, function(d) if (is.list(d)) NA_character_ else d, character(1))
      if (!all(is.na(s) | grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}$", s))) stop("invalid $datetimes value")
      # No zone (naive times): read as UTC, so the result never depends on the host's local zone.
      as.POSIXct(s, format = "%Y-%m-%dT%H:%M:%S", tz = v$tz %||% "UTC")
    },
    "$matrix" = {
      cols <- lapply(v$columns, function(c) vapply(c, function(e) { e <- .sf_dscalar(e); if (is.na(e) && !is.nan(e)) NA_real_ else as.numeric(e) }, numeric(1)))
      m <- if (length(cols)) do.call(cbind, cols) else matrix(numeric(0), nrow = v$nrow, ncol = 0)
      if (!is.null(v$colnames)) colnames(m) <- vapply(v$colnames, function(n) if (is.null(n)) NA_character_ else as.character(n), character(1))
      m
    },
    "$frame" = {
      cols <- vapply(v$columns, as.character, character(1))
      data <- lapply(v$data, sf_dec, tmp = tmp)
      df <- as.data.frame(data, stringsAsFactors = FALSE, check.names = FALSE, col.names = paste0("..c", seq_along(data)))
      names(df) <- cols
      if (!is.null(v$index)) rownames(df) <- sf_dec(v$index, tmp)
      df
    },
    "$panel" = {
      losses <- lapply(sf_dec(v$losses, tmp), as.numeric)
      get(".new_loss_panel", envir = ns)(losses, as.numeric(sf_dec(v$weights, tmp)), sf_dec(v$labels, tmp),
                                         isTRUE(v$labels_are_positional))
    },
    "$file_content" = { p <- file.path(tmp, "panel.json"); writeBin(charToRaw(enc2utf8(v)), p); p },   # the exact text
    "$tmp_path" = file.path(tmp, "saved_panel.json"),
    stop("unknown encoding token ", k))
}

# ---------------------------------------------------------------------------------- call + canon
.sf_lab <- function(v) {
  if (inherits(v, "POSIXt")) {
    s <- format(v, "%H:%M:%S")
    return(ifelse(s == "00:00:00", format(v, "%Y-%m-%d"), format(v, "%Y-%m-%d %H:%M:%S")))
  }
  if (inherits(v, "Date")) return(format(v, "%Y-%m-%d"))
  v
}

# Twin of canon() in sf_cases.py. Results read through a fixed list of fields also carry every other
# field, as "<extra name>", so a field one language adds shows as a difference instead of being dropped.
.sf_compare_fields <- c("previous_champion", "current_champion", "champion_changed", "champion_without_new_periods",
                        "n_new_periods", "old_champion_still_in_mcs", "k_star", "churn_base_rate", "act", "mcs_error")
.sf_with_extras <- function(out, v, known) {
  # list(): assigning NULL with [[<- would delete the field instead of storing a null.
  for (n in setdiff(names(v), known)) out[paste0("<extra ", n, ">")] <- list(v[[n, exact = TRUE]])
  out
}

.sf_canon <- function(fn, v) {
  g <- function(name) v[[name, exact = TRUE]]   # exact field names: `$` would partial-match
  if (inherits(v, "loss_panel")) {
    return(list(models = as.list(names(g("losses"))), losses = lapply(g("losses"), function(x) as.list(as.numeric(x))),
                weights = as.list(as.numeric(g("weights"))), labels = as.list(.sf_lab(g("labels"))),
                labels_are_positional = isTRUE(g("labels_are_positional"))))
  }
  if (inherits(v, "selectionfragility_report")) return(unclass(v))
  switch(fn,
    decision_breakdown = {
      out <- list(k = g("k"), binding_opponent = g("binding_opponent"), removed0 = as.list(g("removed") - 1L))
      if ("ties" %in% names(v)) out$ties <- as.list(g("ties"))
      .sf_with_extras(out, v, c("k", "binding_opponent", "removed", "ties"))
    },
    breakdown_number = .sf_with_extras(list(k = g("k"), removed0 = as.list(g("removed") - 1L)), v, c("k", "removed")),
    per_period_winner = if (is.list(v)) .sf_with_extras(list(winner = g("winner"), tied = as.list(g("tied"))), v, c("winner", "tied")) else v,
    mcs = .sf_with_extras(list(surviving0 = as.list(g("surviving") - 1L), p = g("p"), elimination = g("elimination")),
                          v, c("surviving", "p", "elimination")),
    model_confidence_set = .sf_with_extras(list(surviving = as.list(g("surviving")), p = g("p"), elimination = g("elimination")),
                                           v, c("surviving", "p", "elimination")),
    winner_stability = .sf_with_extras(list(stability = g("stability"), freq = as.list(g("freq")),
                                            `<freq order>` = as.list(names(g("freq")))), v, c("stability", "freq")),
    exchangeable_benchmark = .sf_with_extras(list(median = g("median"), p05 = g("p05"), p95 = g("p95")), v, c("median", "p05", "p95")),
    compare = .sf_with_extras(unclass(v)[.sf_compare_fields], v, .sf_compare_fields),
    fragility = {
      v$responsible <- as.list(.sf_lab(g("responsible")))
      wf <- g("winner_freq")
      if (length(wf) && !is.null(names(wf))) v$`<winner_freq order>` <- as.list(names(wf))
      v$winner_freq <- as.list(wf)
      v
    },
    surprise_concentration = { v$hardest <- .sf_lab(g("hardest")); v },
    summary = , as.data.frame = c(as.list(v), list(`<columns>` = as.list(names(v)))),
    v)
}

# Call with already-decoded arguments; return the canonical outcome. Warnings are kept in the order
# they were raised, with repeats, so both "printed once" and their order are checkable.
sf_run_values <- function(fn, args) {
  ns <- asNamespace("selectionfragility")
  warns <- character(0)
  out <- withCallingHandlers(
    tryCatch({
      # Used as soon as R has it (PARITY.md G1), so the cases then show "fixed"; until then, this stub.
      if (fn == "loss_panel_from_forecasts" && !exists(fn, envir = ns, mode = "function", inherits = FALSE)) {
        stop("loss_panel_from_forecasts() has no R equivalent yet (PARITY.md G1)")
      }
      f <- if (fn %in% c("summary", "as.data.frame")) get(paste0(fn, ".loss_panel"), envir = ns, mode = "function")
           else get(fn, envir = ns, mode = "function")
      if (fn %in% c("summary", "as.data.frame") && "panel" %in% names(args)) {   # the S3 methods' first formals
        names(args)[names(args) == "panel"] <- if (fn == "summary") "object" else "x"
      }
      list(status = "ok", value = .sf_canon(fn, do.call(f, args)))
    }, error = function(e) list(status = "error", error = conditionMessage(e))),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  out$warnings <- as.list(warns)
  out
}

# Twin of scrub_tmp() in sf_cases.py: this run's temp directory, exactly as created, becomes "<dir>".
sf_scrub_tmp <- function(out, tmp) {
  dirs <- unique(c(tmp, normalizePath(tmp, winslash = "/", mustWork = FALSE), normalizePath(tmp, winslash = "\\", mustWork = FALSE)))
  dirs <- dirs[order(nchar(dirs), decreasing = TRUE)]
  sub1 <- function(text) {
    for (d in dirs) for (sep in c("/", "\\")) text <- gsub(paste0(d, sep), "<dir>/", text, fixed = TRUE)
    text
  }
  if (!is.null(out$error)) out$error <- sub1(out$error)
  out$warnings <- lapply(out$warnings, sub1)
  out
}

sf_run_case <- function(case) {
  tmp <- tempfile("sfcase-"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE))
  args <- tryCatch(lapply(case$args, sf_dec, tmp = tmp), error = function(e) e)
  if (inherits(args, "error")) return(list(status = "decode_error", error = conditionMessage(args), warnings = list()))
  sf_scrub_tmp(sf_run_values(case$fn, args), tmp)
}

# An outcome exactly as the replay tools store it (JSON written and read back). Tests, replay and
# the recorder's fidelity check all compare this form, so they judge the same representation.
sf_as_stored <- function(out) {
  jsonlite::fromJSON(jsonlite::toJSON(out, auto_unbox = TRUE, digits = I(17), null = "null", na = "string"),
                     simplifyVector = FALSE)
}

# ------------------------------------------------------------------------------------- fixture I/O
sf_resolve_pool <- function(x, pool) {
  if (is.list(x)) {
    if (length(x) == 1 && identical(names(x), "$pool")) return(pool[[x[[1]]]])
    nm <- names(x)
    out <- lapply(x, sf_resolve_pool, pool = pool)
    names(out) <- nm
    return(out)
  }
  x
}

sf_load_fixture <- function(path) {
  con <- gzfile(path, encoding = "UTF-8")   # reads plain (committed) and gzipped (large) fixtures alike
  data <- jsonlite::fromJSON(paste(readLines(con, warn = FALSE), collapse = "\n"), simplifyVector = FALSE)
  close(con)
  pool <- data$pool
  lapply(data$cases, function(c) { c$args <- sf_resolve_pool(c$args, pool); c$expected <- sf_resolve_pool(c$expected, pool); c })
}

# --------------------------------------------------------------------------------- classification
# Twin of classify() in sf_cases.py; identical rules (see the comments there). Nothing is masked.
# PCRE's \b is ASCII-only by default, matching Python's re.ASCII.
# The first rule: replay temp files' random directory, for a path written in another form than the
# exact one sf_scrub_tmp() replaces.
.sf_literals <- list(c("[^ \\t\\n'\"]*[/\\\\]((?:saved_)?panel\\.json)", "<dir>/\\1"),
                     c("\\bLossPanel\\.from_losses\\b", "loss_panel"), c("\\bLossPanel\\b", "loss_panel"),
                     c("\\bNULL\\b", "None"), c("\\bTRUE\\b", "True"), c("\\bFALSE\\b", "False"),
                     c("\\bnan\\b", "NaN"), c("\\binf\\b", "Inf"))

sf_literal_norm <- function(msg) {
  for (p in .sf_literals) msg <- gsub(p[1], p[2], msg, perl = TRUE)
  trimws(gsub("[ \t\n\r\f\v]+", " ", msg, perl = TRUE), whitespace = "[ \t\n\r\f\v]")
}

sf_contains_phrase <- function(text, phrase) {
  esc <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", phrase, perl = TRUE)
  word <- function(ch) grepl("^[A-Za-z0-9_]$", ch)
  if (nzchar(phrase) && word(substr(phrase, 1, 1))) esc <- paste0("(?<![A-Za-z0-9_])", esc)
  if (nzchar(phrase) && word(substr(phrase, nchar(phrase), nchar(phrase)))) esc <- paste0(esc, "(?![A-Za-z0-9_])")
  grepl(esc, text, perl = TRUE)
}

.sf_na_to_null <- function(x) {
  if (is.character(x) && length(x) == 1 && identical(x, "NA")) return(NULL)
  if (is.list(x)) {
    nm <- names(x)
    out <- lapply(x, function(v) list(.sf_na_to_null(v)))
    out <- lapply(out, `[[`, 1)
    names(out) <- nm
    return(out)
  }
  x
}

.sf_fmt_elems <- function(x) {
  shown <- vapply(utils::head(x, 20), sf_fmt, character(1))
  paste0("[", paste(shown, collapse = ","), if (length(x) > 20) sprintf(",...(%d)", length(x)) else "", "]")
}

sf_fmt <- function(x) {
  if (is.null(x)) return("null")
  if (is.list(x)) {
    if (!is.null(names(x))) return(paste0("{", paste(sort(names(x), method = "radix"), collapse = ","), "}"))
    if (all(vapply(x, function(v) !is.list(v), logical(1)))) return(.sf_fmt_elems(x))
    return(sprintf("[%d]", length(x)))
  }
  if (length(x) != 1) return(.sf_fmt_elems(as.list(x)))
  if (is.logical(x)) return(if (is.na(x)) "null" else if (x) "true" else "false")
  if (is.numeric(x)) {
    x <- as.numeric(x)
    if (is.nan(x)) return("NaN")
    if (is.na(x)) return("null")
    if (is.infinite(x)) return(if (x > 0) "Inf" else "-Inf")
    return(sprintf("%.10g", x))
  }
  substr(as.character(x), 1, 200)
}

.sf_warning_sep <- " >> "   # joins warnings, in the order raised, inside a warning_order key
# Twin of order_key() in sf_cases.py: a backslash and ">>" inside a warning are escaped first.
sf_order_key <- function(warns) {
  esc <- gsub(">>", "\\>>", gsub("\\", "\\\\", warns, fixed = TRUE), fixed = TRUE)
  paste(esc, collapse = .sf_warning_sep)
}

# Twin of fmt_full() in sf_cases.py: every value inside x, untruncated; long renderings become a sha1.
.sf_full_max <- 300L
.sf_sha1 <- function(t) digest::digest(enc2utf8(t), algo = "sha1", serialize = FALSE)
sf_fmt_full <- function(x) {
  go <- function(v) {
    if (is.null(v)) return("null")
    if (is.list(v)) {
      if (!is.null(names(v))) {
        if (!length(v)) return("{}")
        o <- order(names(v), method = "radix")
        return(paste0("{", paste(vapply(o, function(i) paste0(names(v)[i], ":", go(v[[i]])), character(1)),
                                 collapse = ","), "}"))
      }
      return(paste0("[", paste(vapply(v, go, character(1)), collapse = ","), "]"))
    }
    if (length(v) != 1) return(paste0("[", paste(vapply(as.list(v), go, character(1)), collapse = ","), "]"))
    if (is.character(v)) {
      if (is.na(v)) return("null")
      return(if (grepl("\n", v, fixed = TRUE)) paste("text sha1", .sf_sha1(v)) else v)
    }
    sf_fmt(v)
  }
  s <- go(x)
  if (nchar(s, type = "chars") <= .sf_full_max) s else paste("sha1", .sf_sha1(s))
}

sf_failure_key <- function(keys) {
  paste(vapply(keys, function(k) {
    items <- unlist(lapply(k[-1], function(part) if (is.list(part)) sort(as.character(unlist(part)), method = "radix") else as.character(part)))
    paste(c(k[[1]], items), collapse = "|")
  }, character(1)), collapse = "\n")
}

.sf_split_lines <- function(text) {
  parts <- strsplit(text, "\n", fixed = TRUE)[[1]]
  if (!nzchar(text)) return("")
  if (endsWith(text, "\n")) parts <- c(parts, "")      # keep a trailing empty line, as Python's split does
  parts
}

.sf_first_line_diff <- function(a, b) {
  la <- .sf_split_lines(a); lb <- .sf_split_lines(b)
  n <- min(length(la), length(lb)); i <- which(la[seq_len(n)] != lb[seq_len(n)])[1]
  if (is.na(i)) i <- n + 1L
  sprintf("report line %d: expected=%s got=%s", i - 1L, if (i <= length(la)) la[i] else "<end>", if (i <= length(lb)) lb[i] else "<end>")
}

.sf_is_text <- function(x) is.character(x) && length(x) == 1 && !is.na(x)

sf_case_classify <- function(case, ref, out) {
  fails <- list(); keys <- list()
  add <- function(component, detail, key) { fails[[length(fails) + 1]] <<- list(component, detail); keys[[length(keys) + 1]] <<- key }
  if (identical(out$status, "decode_error")) {
    add("decode_error", out$error, list("decode_error"))
  } else if (!identical(ref$status, out$status)) {
    got <- sf_literal_norm(as.character(out$error %||% ""))
    key <- list("status", out$status, got)
    if (identical(out$status, "ok")) key <- c(key, list(sf_fmt_full(.sf_na_to_null(out$value))))
    add("status", sprintf("expected %s, got %s: %s", ref$status, out$status, substr(got, 1, 140)), key)
  } else if (identical(ref$status, "error")) {
    got <- sf_literal_norm(out$error)
    if (!is.null(ref$error_contains)) {
      missing <- Filter(function(p) !sf_contains_phrase(out$error, p), unlist(ref$error_contains))
      if (length(missing)) add("error_text", paste("lacks", paste(missing, collapse = ", "), ":", substr(out$error, 1, 140)), list("error_text", got))
    } else if (sf_literal_norm(ref$error) != got) {
      add("error_text", sprintf("expected: %s | got: %s", substr(ref$error, 1, 140), substr(out$error, 1, 140)), list("error_text", got))
    }
  } else if (identical(ref$status, "ok")) {
    rv <- .sf_na_to_null(ref$value); ov <- .sf_na_to_null(out$value)
    if (.sf_is_text(rv) && .sf_is_text(ov) && grepl("\n", paste0(rv, ov), fixed = TRUE)) {   # report() text
      if (!identical(rv, ov)) {
        add("value", .sf_first_line_diff(rv, ov),
            list("value", paste("text sha1", digest::digest(enc2utf8(ov), algo = "sha1", serialize = FALSE))))
      }
    } else {
      named <- function(x) is.list(x) && !is.null(names(x))
      det <- list()
      if (named(rv) && named(ov) && !identical(sort(names(rv), method = "radix"), sort(names(ov), method = "radix"))) {
        det[[1]] <- list("<fields>", "fields", rv, ov)
      }
      det <- c(det, sf_parity_compare(rv, ov))
      if (length(det)) {
        labels <- vapply(det, function(d) sprintf("%s [%s]", d[[1]], d[[2]]), character(1))
        items <- vapply(det, function(d) {
          f <- if (identical(d[[2]], "fields")) sf_fmt else sf_fmt_full   # <fields>: names only (see sf_cases.py)
          sprintf("%s [%s] %s -> %s", d[[1]], d[[2]], f(d[[3]]), f(d[[4]]))
        }, character(1))
        add("value", sprintf("%s (first: expected=%s got=%s)", paste(utils::head(labels, 6), collapse = "; "),
                             sf_fmt(det[[1]][[3]]), sf_fmt(det[[1]][[4]])),
            list("value", as.list(unique(items))))
      }
    }
  }
  rw <- as.character(unlist(ref$warnings)); ow <- as.character(unlist(out$warnings))
  if (!identical(sort(rw, method = "radix"), sort(ow, method = "radix"))) {
    cnt <- function(x, w) sum(x == w)
    missing <- sort(unique(Filter(function(w) cnt(rw, w) > cnt(ow, w), rw)), method = "radix")
    extra <- sort(unique(Filter(function(w) cnt(ow, w) > cnt(rw, w), ow)), method = "radix")
    add("warnings", sprintf("missing: %s | extra: %s", paste(substr(missing, 1, 90), collapse = "; "), paste(substr(extra, 1, 90), collapse = "; ")),
        list("warnings",
             as.list(vapply(missing, function(w) sprintf("missing %dx: %s", cnt(rw, w) - cnt(ow, w), w), "", USE.NAMES = FALSE)),
             as.list(vapply(extra, function(w) sprintf("extra %dx: %s", cnt(ow, w) - cnt(rw, w), w), "", USE.NAMES = FALSE))))
  } else if (!identical(rw, ow)) {   # the same warnings, raised in a different order
    add("warning_order", paste(substr(ow, 1, 60), collapse = " > "), list("warning_order", sf_order_key(ow)))
  }
  list(failures = fails, fingerprint = if (length(fails)) sf_failure_key(keys) else NULL)
}

# Twin of known_verdict() in sf_cases.py: "pass", "fail", "xfail", "fixed" or "changed".
sf_known_verdict <- function(known, verdict) {
  if (is.null(known)) return(if (length(verdict$failures)) "fail" else "pass")
  if (!length(verdict$failures)) return("fixed")
  if (identical(verdict$fingerprint, known)) "xfail" else "changed"
}

# Twin of known_problem() in sf_cases.py: NULL for "pass"/"xfail", otherwise the failure message.
sf_known_problem <- function(decision, where, known, verdict, lang) {
  if (identical(decision, "pass") || identical(decision, "xfail")) return(NULL)
  msg <- if (identical(decision, "fail")) {
    sprintf("%s: %s", where, paste(vapply(verdict$failures, function(f) paste0(f[[1]], ": ", f[[2]]), ""), collapse = "; "))
  } else if (identical(decision, "fixed")) {
    sprintf("%s now meets its target in %s: rebuild the fixture", where, lang)
  } else if (identical(decision, "changed")) {
    sprintf("%s: known failure changed.\n  was: %s\n  now: %s", where, known, verdict$fingerprint)
  } else {
    sprintf("%s: unknown decision %s", where, paste(format(decision), collapse = " "))
  }
  # sprintf() gives character(0) when any argument is empty, which c(problems, msg) would drop
  # silently: a problem must always come back as one non-empty message.
  if (length(msg) != 1 || is.na(msg) || !nzchar(msg)) msg <- paste("parity case problem (decision:", paste(format(decision), collapse = " "), ")")
  msg
}
