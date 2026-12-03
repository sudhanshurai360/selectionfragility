# Cross-language parity: every panel in parity/fixtures/panels.json must reproduce the outputs
# that R and Python agreed on when the fixture was built (stored as R computed them), exactly to 1e-12
# (3b removed the pending items). The identical fixture file and the Python twin of this test
# (tests/test_parity_panels.py) live in the Python package repository; see parity/PARITY.md for the
# contract. The parity folder is excluded from the CRAN build, so these tests skip there and run under
# devtools::test() and CI.

parity_dir <- normalizePath(file.path(testthat::test_path(), "..", "..", "parity"), mustWork = FALSE)
fixture <- file.path(parity_dir, "fixtures", "panels.json")

test_that("the parity folder matches its manifest (and so the identical copy in the Python repository)", {
  skip_if_not(file.exists(fixture), "parity fixtures not present")
  # Same rule as parity/tools/manifest.py: skip path components starting with "." or named
  # "__pycache__", and the locally regenerated fixtures/large/ folder.
  files <- list.files(parity_dir, recursive = TRUE, all.files = TRUE, include.dirs = FALSE)
  keep <- vapply(strsplit(files, "/", fixed = TRUE), function(p) !any(startsWith(p, ".") | p == "__pycache__"), logical(1))
  files <- files[keep & !startsWith(files, "fixtures/large/") & files != "MANIFEST.md5"]
  files <- sort(files, method = "radix")
  now <- stats::setNames(unname(tools::md5sum(file.path(parity_dir, files))), files)
  lines <- readLines(file.path(parity_dir, "MANIFEST.md5"), warn = FALSE)
  recorded <- stats::setNames(sub("  .*$", "", lines), sub("^[^ ]*  ", "", lines))
  all_files <- sort(union(names(now), names(recorded)), method = "radix")
  status <- vapply(all_files, function(f) {
    if (!f %in% names(now)) "missing:  " else if (!f %in% names(recorded)) "unlisted: "
    else if (now[[f]] != recorded[[f]]) "changed:  " else ""
  }, character(1))
  differs <- nzchar(status)
  bad <- if (any(differs)) paste0("  ", status[differs], all_files[differs]) else character(0)
  expect(length(bad) == 0, paste0(
    "parity/ does not match parity/MANIFEST.md5:\n", paste(bad, collapse = "\n"),
    "\nRe-sync parity/ from the Python repository (never edit it here). A changed file you did not ",
    "edit is corruption (e.g. line-ending conversion)."))
})

test_that("every parity panel reproduces the outputs both languages agreed on", {
  skip_if_not(file.exists(fixture), "parity fixtures not present")
  skip_if_not_installed("digest")   # sf_env_skip_reason() records digest's version
  source(file.path(parity_dir, "tools", "sf_parity.R"), local = TRUE)
  env_reason <- sf_env_skip_reason(file.path(parity_dir, "fixtures", "env.json"))
  if (!is.null(env_reason)) skip(env_reason)   # exact only under the recorded R environment (PARITY.md section 6)
  data <- jsonlite::fromJSON(paste(readLines(fixture, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                             simplifyVector = FALSE)
  panels <- data$panels
  expect_gt(length(panels), 1000)
  failures <- character(0)
  for (p in panels) {
    # The stored outputs are R's as computed on arm64; every field is compared at 1e-12. The only
    # sub-1e-12 difference left is the qt/qnorm-vs-scipy critical value, inside that bound.
    d <- sf_parity_compare(p$expected, sf_parity_compute(p))
    if (length(d) > 0) {
      failures <- c(failures, sprintf("%s (%s): %s", p$id, p$src, paste(vapply(d[seq_len(min(3, length(d)))],
        function(x) sprintf("%s [%s] expected=%s got=%s", x[[1]], x[[2]], paste(format(unlist(x[[3]])), collapse = ","),
                            paste(format(unlist(x[[4]])), collapse = ",")), ""),
        collapse = "; ")))
    }
  }
  expect(length(failures) == 0, paste0(length(failures), " panel(s) differ:\n", paste(utils::head(failures, 10), collapse = "\n")))
})
