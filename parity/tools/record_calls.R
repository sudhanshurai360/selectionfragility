# Record every public-function call the R test suite makes directly (not calls the package makes
# internally), with arguments by parameter name in the encoding of ENCODING.md.
#
# Fidelity check: each new call is replayed in R before it is kept -- encode, write JSON, read it
# back, decode, call -- and compared with a direct call on the test's original arguments (status,
# error text, value, warnings). Calls whose replay differs, and calls with R-only inputs, are not
# kept; both are counted by reason. So every recorded case reproduces its source test in R.
#
# Usage: Rscript record_calls.R <R package source dir> <out.json>
args <- commandArgs(TRUE); pkg_dir <- args[1]; out_file <- args[2]
suppressMessages(devtools::load_all(pkg_dir, quiet = TRUE))
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "sf_parity.R")); source(file.path(here, "sf_cases.R"))
ns <- asNamespace("selectionfragility")
.rec <- new.env()
.rec$calls <- list(); .rec$keys <- character(0); .rec$src <- ""; .rec$busy <- FALSE
.rec$dropped <- character(0)

pkg_depth <- function() sum(vapply(seq_len(sys.nframe()), function(i) identical(environment(sys.function(i)), ns), logical(1)))

drop <- function(reason) .rec$dropped <- c(.rec$dropped, reason)

record <- function(name, orig, a) {
  fm <- names(formals(orig)); nms <- names(a); if (is.null(nms)) nms <- rep("", length(a))
  for (i in seq_along(nms)) if (nzchar(nms[i]) && !nms[i] %in% fm) {          # R partial matching: al = -> alpha
    m <- pmatch(nms[i], setdiff(fm, c("...", nms)))
    if (!is.na(m)) nms[i] <- setdiff(fm, c("...", nms))[m]
  }
  free <- setdiff(fm, c(nms[nzchar(nms)], "...")); j <- 0L
  for (i in seq_along(a)) if (!nzchar(nms[i])) { j <- j + 1L; nms[i] <- if (j <= length(free)) free[j] else paste0("..", j) }
  names(a) <- nms
  # Encode in the C locale: a test may set a comma decimal separator, which toJSON would follow.
  old_loc <- Sys.getlocale("LC_NUMERIC"); old_opt <- options(OutDec = ".")
  Sys.setlocale("LC_NUMERIC", "C"); on.exit({ Sys.setlocale("LC_NUMERIC", old_loc); options(old_opt) }, add = TRUE)
  enc_args <- tryCatch(lapply(a, sf_enc), sf_lang_only = function(e) e)
  if (inherits(enc_args, "sf_lang_only")) return(drop(paste("R-only input:", conditionMessage(enc_args))))
  direct_args <- a
  if (name == "load_loss_panel") {
    if (!(is.character(a$path) && length(a$path) == 1 && file.exists(a$path))) return(drop("load_loss_panel: path not a readable file"))
    txt <- rawToChar(readBin(a$path, "raw", file.size(a$path))); Encoding(txt) <- "UTF-8"   # the exact text
    enc_args$path <- list(`$file_content` = txt)
  }
  tmp <- tempfile("sfrec-"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  if (name == "load_loss_panel") {
    # The direct call reads the same temporary file the replay will, so messages that quote the
    # path agree.
    direct_args$path <- file.path(tmp, "panel.json"); file.copy(a$path, direct_args$path)
  }
  if (name == "save_loss_panel") {
    enc_args$path <- list(`$tmp_path` = TRUE)
    direct_args$path <- file.path(tmp, "saved_panel.json")
  }
  case <- list(fn = name, args = enc_args)
  json <- jsonlite::toJSON(case, auto_unbox = TRUE, digits = I(17), null = "null")
  key <- digest::digest(as.character(json))
  if (key %in% .rec$keys) return(invisible())
  # Fidelity check: the decoded replay must reproduce a direct call on the original arguments.
  direct <- sf_run_values(name, direct_args)
  replay <- sf_as_stored(sf_run_case(jsonlite::fromJSON(json, simplifyVector = FALSE)))
  verdict <- sf_case_classify(case, sf_as_stored(direct), replay)
  if (length(verdict$failures)) return(drop(paste0("fidelity (", name, "): ", verdict$failures[[1]][[1]])))
  .rec$keys <- c(.rec$keys, key)
  # The outcome's status and error text let build_cases.py keep every distinct error path.
  outcome <- list(status = direct$status, error = direct$error %||% "", warnings = as.list(unlist(direct$warnings)))
  .rec$calls[[length(.rec$calls) + 1L]] <- c(list(src = .rec$src), case, list(outcome = outcome))
}

make_wrapper <- function(name, orig) {
  force(name); force(orig)
  function(...) {
    a <- list(...)
    if (!.rec$busy && pkg_depth() == 0) {
      .rec$busy <- TRUE
      tryCatch(record(name, orig, a), error = function(e) drop(paste("recorder error:", conditionMessage(e))),
               finally = .rec$busy <- FALSE)
    }
    do.call(orig, a)
  }
}

for (nm in getNamespaceExports(ns)) {
  orig <- get(nm, envir = ns)
  if (!is.function(orig)) next
  w <- make_wrapper(nm, orig)
  for (env in list(ns, as.environment("package:selectionfragility"))) {
    if (exists(nm, envir = env, inherits = FALSE)) {
      if (bindingIsLocked(nm, env)) unlockBinding(nm, env)
      assign(nm, w, envir = env)
    }
  }
}
# S3 methods: the test environment finds summary.loss_panel / as.data.frame.loss_panel in the
# namespace before the S3 registry, so wrap both the namespace binding and the registration.
for (m in c("summary", "as.data.frame")) {
  meth <- paste0(m, ".loss_panel")
  orig <- get(meth, envir = ns)
  w <- make_wrapper(m, orig)
  if (bindingIsLocked(meth, ns)) unlockBinding(meth, ns)
  assign(meth, w, envir = ns)
  registerS3method(m, "loss_panel", w, envir = ns)
}

files <- list.files(file.path(pkg_dir, "tests", "testthat"), "^test-.*[.]R$", full.names = TRUE)
files <- files[!grepl("test-parity-", files)]
failed <- character(0)
for (f in files) {
  .rec$src <- paste0("R:", sub("^test-(.*)[.]R$", "\\1", basename(f)))
  res <- suppressWarnings(suppressMessages(testthat::test_file(f, reporter = "silent", package = "selectionfragility")))
  df <- as.data.frame(res)
  bad <- df$test[df$failed > 0 | df$error]
  if (length(bad)) failed <- c(failed, paste0(basename(f), ": ", bad))
}
# Recording runs each call twice more while the test's own spies and timers are active, so a few
# tests that count calls or time themselves fail here (calls after their failing line are not
# recorded). List them, so any other failure is noticed.
cat(sprintf("R tests failing under recording: %d\n", length(failed))); if (length(failed)) cat(paste0("  ", failed, "\n"), sep = "")
cat(sprintf("R recorded %d calls; not kept: %d\n", length(.rec$calls), length(.rec$dropped)))
if (length(.rec$dropped)) print(sort(table(sub(":.*", "", .rec$dropped)), decreasing = TRUE))
if (length(.rec$dropped)) print(utils::head(sort(table(.rec$dropped), decreasing = TRUE), 15))
dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
jsonlite::write_json(list(format = 2, calls = .rec$calls, dropped = as.list(.rec$dropped)), out_file,
                     auto_unbox = TRUE, digits = I(17), null = "null")
