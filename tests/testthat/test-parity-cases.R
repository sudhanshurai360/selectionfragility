# Cross-language parity: every shared call case (parity/fixtures/cases.json) must meet its
# target outcome. The cases are the calls the R and Python test suites make, recorded and replayed
# in both languages; the Python twin of this test is tests/test_parity_cases.py.
#
# A case whose `known_failing` has an "r" entry is an expected failure only while R fails it in
# exactly that recorded way; if the failure changes in any way, or the case starts passing, it is
# reported here until the fixture is rebuilt. Bootstrap-dependent values are compared too; until the
# shared random-number generator lands (PARITY.md step 4) their differences are known failures. The default run uses the fast
# tier; set SF_PARITY_FULL=1 to include the slow cases (and the large file,
# parity/fixtures/large/, when present: regenerated and run locally only). The parity folder is excluded from the CRAN
# build, so this test skips there.

parity_dir <- normalizePath(file.path(testthat::test_path(), "..", "..", "parity"), mustWork = FALSE)
cases_file <- file.path(parity_dir, "fixtures", "cases.json")

test_that("every shared call case meets its target outcome (or is a recorded, still-failing known gap)", {
  skip_if_not(file.exists(cases_file), "parity fixtures not present")
  skip_if_not_installed("digest")
  source(file.path(parity_dir, "tools", "sf_parity.R"), local = TRUE)
  env_reason <- sf_env_skip_reason(file.path(parity_dir, "fixtures", "env.json"))
  if (!is.null(env_reason)) skip(env_reason)   # exact only under the recorded R environment (PARITY.md section 6)
  source(file.path(parity_dir, "tools", "sf_cases.R"), local = TRUE)
  full <- identical(Sys.getenv("SF_PARITY_FULL"), "1")
  cases <- Filter(function(c) full || identical(c$tier, "fast"), sf_load_fixture(cases_file))
  large_file <- file.path(parity_dir, "fixtures", "large", "cases_large.json.gz")
  if (full && file.exists(large_file)) cases <- c(cases, sf_load_fixture(large_file))
  expect_gt(length(cases), 4000)
  problems <- character(0)
  for (case in cases) {
    verdict <- sf_case_classify(case, case$expected, sf_as_stored(sf_run_case(case)))
    known <- case$known_failing$r
    where <- sprintf("%s %s (from %s)", case$id, case$fn, case$src[[1]])
    stopifnot(length(where) == 1)   # a case without id, fn or src would otherwise hide its problems
    problems <- c(problems, sf_known_problem(sf_known_verdict(known, verdict), where, known, verdict, "R"))
  }
  expect(length(problems) == 0, paste0(length(problems), " problem(s):\n", paste(utils::head(problems, 15), collapse = "\n")))
})

test_that("the comparison gives the specified keys and known-failure decisions (twin of the Python test)", {
  skip_if_not(file.exists(cases_file), "parity fixtures not present")
  skip_if_not_installed("digest")
  source(file.path(parity_dir, "tools", "sf_parity.R"), local = TRUE)
  source(file.path(parity_dir, "tools", "sf_cases.R"), local = TRUE)
  # Synthetic outcomes in stored (JSON-read) form.
  ok <- function(v, w = list()) list(status = "ok", value = v, warnings = w)
  err <- list(status = "error", error = "bad", warnings = list())
  W <- "T/K < 10: results are unreliable"
  cl <- function(ref, out) sf_case_classify(list(), ref, out)
  expect_identical(cl(ok(list(a = 1), list(W, W)), ok(list(a = 1), list(W)))$fingerprint, paste0("warnings|missing 1x: ", W))
  expect_identical(cl(ok(list(a = 1), list(W)), ok(list(a = 1), list(W, W)))$fingerprint, paste0("warnings|extra 1x: ", W))
  expect_identical(cl(ok(list(a = 1)), ok(list(a = 1, b = list(x = list(1, 2)))))$fingerprint,
                   "value|<fields> [fields] {a} -> {a,b}|b [missing-field] null -> {x:[1,2]}")
  k05 <- cl(err, ok(list(k = list(x = 0.5)))); v025 <- cl(err, ok(list(k = list(x = 0.25))))
  expect_identical(k05$fingerprint, "status|ok||{k:{x:0.5}}")
  expect_identical(v025$fingerprint, "status|ok||{k:{x:0.25}}")
  expect_identical(sf_known_verdict(NULL, cl(ok(1), ok(1))), "pass")
  expect_identical(sf_known_verdict(NULL, v025), "fail")
  expect_identical(sf_known_verdict(k05$fingerprint, k05), "xfail")
  expect_identical(sf_known_verdict(k05$fingerprint, v025), "changed")
  expect_identical(sf_known_verdict(k05$fingerprint, cl(err, err)), "fixed")
  # Counts above 1, in both directions.
  expect_identical(cl(ok(1, list(W, W, W)), ok(1, list(W)))$fingerprint, paste0("warnings|missing 2x: ", W))
  expect_identical(cl(ok(1, list(W)), ok(1, list("v", "v")))$fingerprint, paste0("warnings|missing 1x: ", W, "|extra 2x: v"))
  # The same warnings in another order; and the same order passes.
  expect_identical(cl(ok(1, list(W, "v")), ok(1, list("v", W)))$fingerprint, paste0("warning_order|v >> ", W))
  expect_null(cl(ok(1, list(W, "v")), ok(1, list(W, "v")))$fingerprint)
  # Temp-file paths keep the file's name; only the random directory is replaced.
  expect_identical(sf_literal_norm("a '/var/T//Rtmp1/sfcase-2/panel.json' b C:\\U\\t\\saved_panel.json"),
                   "a '<dir>/panel.json' b <dir>/saved_panel.json")
  # Only "pass" and "xfail" are acceptable; every other decision, known or not, is a problem.
  kp <- function(d, known, v) sf_known_problem(d, "c", known, v, "R")
  expect_null(kp("pass", NULL, cl(ok(1), ok(1))))
  expect_null(kp("xfail", k05$fingerprint, k05))
  expect_true(startsWith(kp("fail", NULL, v025), "c: status: expected error, got ok"))
  expect_identical(kp("fixed", k05$fingerprint, cl(err, err)), "c now meets its target in R: rebuild the fixture")
  expect_identical(kp("changed", k05$fingerprint, v025),
                   "c: known failure changed.\n  was: status|ok||{k:{x:0.5}}\n  now: status|ok||{k:{x:0.25}}")
  one_message <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  for (odd in list("", "Pass", "xfailed", NA_character_, NULL, character(0), c("pass", "xfail"))) expect_true(one_message(kp(odd, NULL, v025)))
  # An empty `where` must not make a problem vanish (sprintf() returns character(0) on empty input).
  for (d in c("fail", "fixed", "changed", "odd")) expect_true(one_message(sf_known_problem(d, character(0), k05$fingerprint, v025, "R")))
  expect_identical(sf_known_problem("fixed", "c", NULL, cl(err, err), "X"), "c now meets its target in X: rebuild the fixture")
})

test_that("canon keeps extra fields (even NULL ones) and name order (twin of the Python test)", {
  skip_if_not(file.exists(cases_file), "parity fixtures not present")
  skip_if_not_installed("digest")
  source(file.path(parity_dir, "tools", "sf_parity.R"), local = TRUE)
  source(file.path(parity_dir, "tools", "sf_cases.R"), local = TRUE)
  ws <- .sf_canon("winner_stability", list(stability = 0.5, freq = c(b = 0.2, a = 0.8)))
  expect_identical(ws$`<freq order>`, list("b", "a"))
  db <- .sf_canon("decision_breakdown", list(k = 1L, binding_opponent = "b", removed = 2L, foo = NULL, bar = 3))
  expect_true("<extra foo>" %in% names(db))
  expect_null(db$`<extra foo>`)
  expect_identical(db$`<extra bar>`, 3)
  cr <- structure(c(stats::setNames(rep(list(NULL), length(.sf_compare_fields)), .sf_compare_fields), list(foo = NULL)),
                  class = "change_report")
  expect_true("<extra foo>" %in% names(.sf_canon("compare", cr)))
  fr <- .sf_canon("fragility", list(responsible = character(0), winner_freq = c(b = 0.5, a = 0.5)))
  expect_identical(fr$`<winner_freq order>`, list("b", "a"))
  expect_false("<winner_freq order>" %in% names(.sf_canon("fragility", list(responsible = character(0), winner_freq = numeric(0)))))
})

test_that("the warning-order key is unambiguous; the environment check (twins of the Python tests)", {
  skip_if_not(file.exists(cases_file), "parity fixtures not present")
  skip_if_not_installed("digest")
  source(file.path(parity_dir, "tools", "sf_parity.R"), local = TRUE)
  source(file.path(parity_dir, "tools", "sf_cases.R"), local = TRUE)
  expect_false(identical(sf_order_key(c("x >> x", "x", "y")), sf_order_key(c("x", "x >> x", "y"))))
  expect_identical(sf_order_key(c("a\\b", "x >> y")), "a\\\\b >> x \\>> y")
  old <- Sys.getenv("SF_PARITY_STRICT", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("SF_PARITY_STRICT") else Sys.setenv(SF_PARITY_STRICT = old), add = TRUE)
  Sys.unsetenv("SF_PARITY_STRICT")
  f <- tempfile(fileext = ".json")
  expect_match(sf_env_skip_reason(f), "no build environment")
  write_env <- function(r) jsonlite::write_json(list(python = "0.0", r = r), f, auto_unbox = TRUE)
  write_env(sf_r_env()); expect_null(sf_env_skip_reason(f))      # the Python entries are Python's business
  write_env(utils::modifyList(sf_r_env(), list(MCS = "0.0.1"))); expect_match(sf_env_skip_reason(f), "MCS 0.0.1")
  write_env(utils::modifyList(sf_r_env(), list(machine = "other"))); expect_match(sf_env_skip_reason(f), "machine other")
  Sys.setenv(SF_PARITY_STRICT = "1"); expect_null(sf_env_skip_reason(f))
})

test_that("no stored target holds a replay's temp directory", {
  skip_if_not(file.exists(cases_file), "parity fixtures not present")
  skip_if_not_installed("digest")
  source(file.path(parity_dir, "tools", "sf_parity.R"), local = TRUE)
  source(file.path(parity_dir, "tools", "sf_cases.R"), local = TRUE)
  text <- paste(readLines(cases_file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("sfcase-|Rtmp|/var/folders/|\\\\\\\\Temp\\\\\\\\|/tmp/tmp", text, perl = TRUE))
})

test_that("sf_scrub_tmp replaces the run's own temp directory (twin of the Python test)", {
  skip_if_not(file.exists(cases_file), "parity fixtures not present")
  skip_if_not_installed("digest")
  source(file.path(parity_dir, "tools", "sf_parity.R"), local = TRUE)
  source(file.path(parity_dir, "tools", "sf_cases.R"), local = TRUE)
  d <- tempfile("sfscrub-"); dir.create(d); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  r <- normalizePath(d, winslash = "/")
  out <- sf_scrub_tmp(list(status = "error", error = sprintf("'%s/panel.json' or '%s/b.csv' or '%s\\x.json' or '%s'", d, r, d, d)), d)
  expect_identical(out$error, sprintf("'<dir>/panel.json' or '<dir>/b.csv' or '<dir>/x.json' or '%s'", d))
  expect_identical(out$warnings, list())
  expect_identical(sf_scrub_tmp(list(warnings = list(paste0(d, "/a"), "none")), d)$warnings, list("<dir>/a", "none"))
})
