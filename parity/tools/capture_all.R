# Capture every (losses, weights) pair that the R package accepts while running its full test
# suite. Hooks loss_panel() and the internal .validate_losses() (which every (L, w) function calls).
# Records only after the original function returns without error. Writes <out_dir>/captured_R.json.
# Usage: Rscript capture_all.R <R package source dir> <out_dir>
args <- commandArgs(TRUE); pkg_dir <- args[1]; out_dir <- args[2]
suppressMessages(devtools::load_all(pkg_dir, quiet = TRUE))
ns <- asNamespace("selectionfragility")
.cap <- new.env(); .cap$rows <- list(); .cap$keys <- character(0); .cap$src <- ""
record <- function(L, w) {
  if (!is.list(L) || length(L) < 2 || is.null(names(L))) return()
  vals <- lapply(L, function(v) as.numeric(v))
  T <- length(vals[[1]])
  if (T * length(vals) > 60000) return()
  wv <- if (is.null(w)) rep(1, T) else as.numeric(w)
  key <- digest::digest(list(names(vals), vals, wv))
  if (key %in% .cap$keys) return()
  .cap$keys <- c(.cap$keys, key)
  .cap$rows[[length(.cap$rows) + 1]] <- list(src = .cap$src, models = names(vals), losses = vals, weights = wv)
}
orig_lp <- get("loss_panel", ns); orig_vl <- get(".validate_losses", ns)
hook_lp <- function(data, weights = NULL, labels = NULL) {
  p <- orig_lp(data, weights = weights, labels = labels); record(p$losses, p$weights); p
}
# Record only top-level calls: exactly one package frame (the public function a test called)
# above this hook. Deeper calls are internal (e.g. bootstrap resamples).
pkg_depth <- function() {
  n <- sys.nframe()
  sum(vapply(seq_len(n), function(i) identical(environment(sys.function(i)), ns), logical(1)))
}
.cap$depths <- integer(0)
hook_vl <- function(L, w = NULL) { T <- orig_vl(L, w); d <- pkg_depth(); .cap$depths <- c(.cap$depths, d); if (d == 1) record(L, w); T }
for (env in list(ns, as.environment("package:selectionfragility"))) {
  for (nm in c("loss_panel", ".validate_losses")) {
    if (!exists(nm, envir = env, inherits = FALSE)) next
    if (bindingIsLocked(nm, env)) unlockBinding(nm, env)
    assign(nm, if (nm == "loss_panel") hook_lp else hook_vl, envir = env)
  }
}
files <- list.files(file.path(pkg_dir, "tests", "testthat"), "^test-.*[.]R$", full.names = TRUE)
files <- files[!grepl("test-parity-", files)]   # the parity tests replay fixtures; never capture from them
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
for (f in files) {
  .cap$src <- paste0("R:", sub("^test-(.*)[.]R$", "\\1", basename(f)))
  suppressWarnings(suppressMessages(testthat::test_file(f, reporter = "silent", package = "selectionfragility")))
}
print(table(pmin(.cap$depths, 5))); cat("R unique panels captured:", length(.cap$rows), "from", length(files), "test files\n")
jsonlite::write_json(.cap$rows, file.path(out_dir, "captured_R.json"), digits = I(17), auto_unbox = FALSE)
