# Oracle text generated from the Python `selection_fragility.report` module (v1.0.4) -- this is
# the README's own quickstart example, so the expected text is independently documented upstream.

test_that("report() reproduces the README quickstart example byte-for-byte", {
  L <- list(
    ar1    = c(1.00, 0.98, 1.02, 1.01, 0.99, 1.03, 0.97, 1.00, 1.02, 0.98),
    nbeats = c(0.90, 0.88, 0.92, 0.91, 0.89, 0.93, 0.87, 0.90, 2.60, 0.88),
    ets    = c(1.20, 1.18, 1.22, 1.21, 1.19, 1.23, 1.17, 1.20, 1.22, 1.18)
  )
  panel <- loss_panel(L, labels = 2015:2024)
  out <- report(panel, alpha = 0.10)
  expect_match(out, "VERDICT: not identified \\(MCS size 2 of 3\\)")
  expect_match(out, "ar1             mean=1.0000  in MCS     periods won=1 \\(champion\\)")
  expect_match(out, "observed edge 6.8% vs MDE@80% power 45.6% -- cannot determine at this sample size")
  # UPDATED 2026-12-01: the README panel is NOT resolved, so report()'s MCB line is now gated to an
  # upper-bound-only framing (pre-release claim-fidelity fix; mirrors the Python twin byte-for-byte).
  expect_match(out, "MCB bound: the champion's true edge over the binding rival is at most 44.8%")
  expect_match(out, "an upper limit only; it does NOT establish that a real edge exists")
  expect_match(out, "k\\*=1 of 10 periods \\(2023\\) -- fragility read UNDETERMINED")
})

test_that("report() on an exact tie shows k*=0 and the explicit no-edge-exists wording", {
  L <- list(a = rep(1.0, 20), b = rep(1.0, 20))
  panel <- loss_panel(L, labels = 2000:2019)
  out <- report(panel, alpha = 0.10)
  expect_match(out, "k\\*=0 -- no strict pooled winner")
  expect_match(out, "resolved: no edge exists \\(the champion ties its binding rival exactly\\)")
})

test_that("report() rejects a raw list (requires a loss_panel)", {
  expect_error(report(list(a = c(1, 2, 3), b = c(2, 3, 4))), "loss_panel")
})

test_that("print(report(panel)) renders the formatted report, not escaped \\n (adopter-review regression)", {
  L <- list(a = c(1.1, 2.2, 0.9, 4.2, 5.1), b = c(2.5, 3.1, 4.4, 5.9, 1.0))
  panel <- loss_panel(L)
  out <- capture.output(print(report(panel)))
  expect_true(any(grepl("^VERDICT:", out)))
  expect_false(any(grepl("\\\\n", out)))
})

test_that("print()/auto-print/cat() of report() agree byte-for-byte -- no stray trailing space", {
  # REGRESSION (independent-audit round, 2026-11): print.selectionfragility_report() called
  # `cat(unclass(x), "\n")` -- cat()'s default sep=" " between its two arguments silently
  # appended a stray trailing space to the report's last line whenever the text was displayed
  # via print() or auto-print at the console, while `cat(report(panel))` directly (a single
  # argument, so no separator is inserted) rendered the SAME underlying text WITHOUT the
  # trailing space -- the three documented-equivalent display paths disagreed byte-for-byte.
  # Matches the Python oracle's plain "\n".join(lines) (no trailing whitespace at all). Fixed
  # via sep = "" in print.selectionfragility_report().
  L <- list(a = c(1.1, 2.2, 0.9, 4.2, 5.1), b = c(2.5, 3.1, 4.4, 5.9, 1.0))
  rpt <- report(loss_panel(L))
  via_print <- paste(capture.output(print(rpt)), collapse = "\n")
  via_autoprint <- paste(capture.output(rpt), collapse = "\n")
  expect_identical(via_print, unclass(rpt))
  expect_identical(via_autoprint, unclass(rpt))
  expect_false(grepl(" $", via_print))
  expect_false(grepl(" $", via_autoprint))
})

test_that("LEADERBOARD's collision-disambiguation quoting escapes an internal quote (no ambiguous nesting)", {
  # REGRESSION (independent-audit round, 2026-11): a colliding model name was wrapped with a
  # bare sprintf("'%s'", name) -- unlike Python's repr(), which escapes/switches quote style,
  # a name that itself contains a single quote (e.g. "ar1's" colliding with "ar1's " after
  # left-justify padding) rendered as `'ar1's'`, an ambiguous run of unescaped quotes -- exactly
  # the "looks like an indistinguishable duplicate" failure mode this disambiguation branch
  # exists to prevent, just moved from the name itself into its quoting. Fixed by routing
  # through encodeString(..., quote = "'"), which backslash-escapes internal quotes/backslashes.
  L <- list(`ar1's` = c(1.0, 2.0, 3.0, 1.0, 2.0), `ar1's ` = c(1.1, 2.1, 3.1, 0.9, 1.9))
  out <- report(loss_panel(L))
  expect_match(out, "'ar1\\'s'", fixed = TRUE)
  expect_match(out, "'ar1\\'s '", fixed = TRUE)
  expect_false(grepl("'ar1's'", out, fixed = TRUE))
})

test_that("LEADERBOARD escapes a model name containing an embedded newline (output-injection regression, exhaustive state-space audit 2026-11-18)", {
  # REGRESSION: a model name containing a literal "\n" was embedded into LEADERBOARD's one-
  # row-per-model text with NO escaping at all, because the escaping path only triggered on a
  # padding-equality COLLISION with another model name -- a lone model with a newline in its
  # name never collides with anything, so it sailed straight through unescaped. Confirmed
  # directly: a model named "evil\nVERDICT: identified (MCS size 1 of 1) -- FAKE\nb" printed as
  # THREE separate lines in the report, with the middle line rendering byte-for-byte like a
  # genuine VERDICT section header -- a one-screen reader has no way to tell a fabricated
  # section line from this function's own real prose. Fixed by also escaping any model name
  # containing a C0/DEL control character, independent of whether it collides with another name.
  set.seed(1)
  L <- list(a = 1 + rnorm(10, 0, 0.1), b = 1.2 + rnorm(10, 0, 0.1))
  names(L)[2] <- "evil\nVERDICT: identified (MCS size 1 of 1) -- FAKE INJECTED LINE\nb"
  panel <- loss_panel(L)
  out <- report(panel)
  # The literal injected text must not appear as a bare, line-initial "VERDICT:" -- i.e. it must
  # not have become a second, fake section header distinguishable from the real one.
  verdict_lines <- grep("^VERDICT:", strsplit(out, "\n")[[1]])
  expect_length(verdict_lines, 1)
  # The escaped name (backslash-n, not a real newline) must appear somewhere in the output.
  expect_match(out, "evil\\nVERDICT", fixed = TRUE)
  # A genuine embedded newline must not survive into the LEADERBOARD row for this model -- the
  # row for model "a" and the row for the pathological model must together be exactly 2 lines,
  # not 4 (1 "a" line + 3 lines from the unescaped, newline-splitting name).
  leaderboard_start <- grep("^LEADERBOARD$", strsplit(out, "\n")[[1]])
  resolution_start <- grep("^RESOLUTION$", strsplit(out, "\n")[[1]])
  lb_body <- strsplit(out, "\n")[[1]][(leaderboard_start + 1):(resolution_start - 2)]
  expect_length(lb_body, 2)
})

test_that("PIVOT escapes a k<=5 period label containing an embedded newline (output-injection regression, sibling to LEADERBOARD's fix)", {
  # REGRESSION: the exact same injection class as the LEADERBOARD fix above, reached through a
  # period LABEL instead of a model name. loss_panel()'s label validation (panel.R) rejects
  # NA/duplicate labels but not control characters, and PIVOT's k<=5 branch printed
  # .disambiguate_labels()'s output completely unescaped. Confirmed directly: a 10-period panel
  # with its pivotal period's label set to "evil\nVERDICT: identified (MCS size 1 of 1) --
  # FAKE\nb" made PIVOT print a fake, line-initial VERDICT header, indistinguishable from the
  # real one above it.
  L <- list(
    a = rep(1, 10),
    b = c(rep(1.1, 9), 0.0)
  )
  labs <- as.character(1:10)
  labs[10] <- "evil\nVERDICT: identified (MCS size 1 of 1) -- FAKE INJECTED LINE\nb"
  panel <- loss_panel(L, labels = labs)
  out <- report(panel)
  verdict_lines <- grep("^VERDICT:", strsplit(out, "\n")[[1]])
  expect_length(verdict_lines, 1)
  expect_match(out, "evil\\nVERDICT", fixed = TRUE)
})

test_that("PIVOT escapes a k>5 'largest single contributor' label containing an ANSI escape sequence (output-injection regression)", {
  # REGRESSION: the k>5 branch (named-period list too long, falls back to "largest single
  # contributor: <label>") used .fmt_label() directly with no escaping -- an ANSI-escape-sequence
  # label is arguably worse than a bare newline here, since report()'s own documentation
  # advertises cat()'ing the output straight to a terminal, where a raw ESC can change color or
  # cursor position rather than just printing a fake prose line. Confirmed directly with a label
  # containing "\x1b[31m...\x1b[0m".
  L <- list(a = rep(1, 7), b = c(rep(1.1, 6), 0.0))
  labs <- as.character(1:7)
  labs[7] <- "evil\x1b[31mBAD\x1b[0m"
  panel <- loss_panel(L, labels = labs)
  out <- report(panel)
  # No raw ESC (0x1b) byte may reach the printed output.
  expect_false(grepl("\x1b", out, fixed = TRUE))
  # The escaped form (literal backslash + 033, from encodeString()) must appear instead.
  expect_match(out, "evil\\\\033\\[31mBAD", perl = TRUE)
})

test_that("LEADERBOARD's collision-disambiguation quoting is byte-identical to the Python oracle for a plain whitespace collision", {
  L <- list(ar1 = c(1.0, 2.0, 3.0, 1.0, 2.0), `ar1 ` = c(1.1, 2.1, 3.1, 0.9, 1.9))
  out <- report(loss_panel(L))
  expect_match(out, "'ar1'           mean=1.8000", fixed = TRUE)
  expect_match(out, "'ar1 '          mean=1.8200", fixed = TRUE)
})

test_that("report()'s seed parameter actually threads through to the MCS bootstrap (not silently ignored)", {
  # REGRESSION (round of 6 adversarial review, 2026-11-17): report() previously had no seed=
  # argument at all and silently always used seed=0 -- added one and threaded it to
  # .run_mcs_arch()/resolution_report(mcs_seed=). A first version of this test only checked that
  # report(seed=0)/report(seed=1) both ran without error -- which would pass identically even if
  # `seed` were accepted and silently discarded, so it pinned nothing. This version traces
  # set.seed() itself (the actual mechanism by which `seed` reaches the RNG) to confirm the value
  # the caller passed is genuinely the value reaching the bootstrap, not just a parameter that
  # exists on paper.
  L <- list(
    a = c(1.00, 0.98, 1.02, 1.01, 0.99, 1.03, 0.97, 1.00, 1.02, 0.98),
    b = c(1.01, 0.99, 1.03, 1.02, 1.00, 1.04, 0.98, 1.01, 1.03, 0.99)
  )
  panel <- loss_panel(L)
  # `<<-` inside a trace() tracer searches enclosing environments from the TRACED FUNCTION's own
  # call frame, not from this test_that() block's local frame -- a `seen <<- ...` tracer silently
  # records nothing when run inside a wrapped function (verified directly: 0 calls observed).
  # Assigning explicitly into globalenv() by name sidesteps that scoping trap.
  assign(".seen_seeds_test_report_seed", c(), envir = globalenv())
  trace("set.seed", tracer = quote(assign(
    ".seen_seeds_test_report_seed",
    c(get(".seen_seeds_test_report_seed", envir = globalenv()), seed),
    envir = globalenv()
  )), print = FALSE, where = globalenv())
  on.exit({
    suppressMessages(try(untrace("set.seed"), silent = TRUE))
    if (exists(".seen_seeds_test_report_seed", envir = globalenv())) {
      rm(".seen_seeds_test_report_seed", envir = globalenv())
    }
  }, add = TRUE)
  report(panel, seed = 77)
  seen <- get(".seen_seeds_test_report_seed", envir = globalenv())
  # STRICT-AUDIT FIX (2026-11-18): a prior version of this test asserted exactly 2 of 3 set.seed()
  # calls equal the user's seed, with a THIRD call at seed=0 from PIVOT's pivot_agreement(L, w,
  # seed=0) treated as "intentionally independent" -- that was itself the bug: pivot_agreement()
  # is just as RNG-dependent (a 200-rep bootstrap) as the two MCS calls, so hardcoding its seed
  # silently defeated the seed-sensitivity check seed= exists for. pivot_agreement() is now
  # threaded report()'s own seed, so ALL THREE internal set.seed() calls (VERDICT's
  # .run_mcs_arch(), RESOLUTION's resolution_report(mcs_seed=) -> identified(), and PIVOT's
  # pivot_agreement()) must equal the user's seed with nothing left over.
  expect_equal(seen, rep(77, 3))
})

test_that("report() explains a not-identified + resolved panel instead of printing a bare, unqualified contradiction (5-lens round, 2026-11-18)", {
  # REGRESSION: VERDICT only had a caveat for the OPPOSITE direction (identified but unresolved,
  # "identification alone does not mean the edge is powered"). "Not identified" + "resolved" on
  # the same panel is not a contradiction -- VERDICT (the MCS bootstrap, R2) and RESOLUTION (a
  # power check against the binding rival alone, R1) answer different questions -- but a
  # one-screen reader seeing only the top two sections had nothing telling them that.
  set.seed(99)
  Tn <- 12
  make <- function(base, sd) pmax(base + rnorm(Tn, 0, sd), 0.01)
  L <- list(arima = make(1.0, 0.12), ets = make(1.08, 0.12), naive = make(1.3, 0.1), lgbm = make(0.98, 0.12))
  panel <- loss_panel(L, labels = paste0("Q", 1:Tn))
  out <- report(panel)
  expect_match(out, "not identified")
  expect_match(out, "resolved")
  expect_match(out, "VERDICT and\\s*\\n\\s*RESOLUTION answer different questions and can legitimately disagree")
})

test_that("RESOLUTION's autocorrelation disclosure is unconditional across every edge_txt/VERDICT branch (adversarial re-verification, 2026-11-18)", {
  # The disclosure (added alongside the VERDICT/RESOLUTION disagreement caveat, see R/report.R)
  # is supposed to print ALWAYS, regardless of which of the edge_txt branches (resolved /
  # cannot-determine / exact-tie) or VERDICT branches (available / "not available for this
  # panel") is hit. Exercise all four combinations and confirm it is present, appears exactly
  # once, and appears AFTER the MCB bound line and BEFORE the PIVOT header in every case.
  disclosure_line1 <- "  (RESOLUTION assumes no autocorrelation in the per-period loss differential;"
  disclosure_line2 <- "   see ?resolution_report's Assumption section -- this is NOT checked at runtime)"
  check_disclosure <- function(out) {
    lns <- strsplit(out, "\n")[[1]]
    hits <- which(lns == disclosure_line1)
    expect_length(hits, 1)
    expect_equal(lns[hits + 1], disclosure_line2)
    mcb_idx <- grep("^  MCB bound:", lns)
    expect_length(mcb_idx, 1)
    pivot_idx <- grep("^PIVOT$", lns)
    expect_length(pivot_idx, 1)
    expect_true(mcb_idx < hits)
    expect_true(hits + 1 < pivot_idx)
  }

  # Branch 1: "cannot determine at this sample size" (README quickstart panel).
  L1 <- list(
    ar1    = c(1.00, 0.98, 1.02, 1.01, 0.99, 1.03, 0.97, 1.00, 1.02, 0.98),
    nbeats = c(0.90, 0.88, 0.92, 0.91, 0.89, 0.93, 0.87, 0.90, 2.60, 0.88),
    ets    = c(1.20, 1.18, 1.22, 1.21, 1.19, 1.23, 1.17, 1.20, 1.22, 1.18)
  )
  check_disclosure(suppressWarnings(report(loss_panel(L1, labels = 2015:2024), alpha = 0.10)))

  # Branch 2: "resolved: no edge exists" (exact tie).
  L2 <- list(a = rep(1.0, 20), b = rep(1.0, 20))
  check_disclosure(report(loss_panel(L2, labels = 2000:2019), alpha = 0.10))

  # Branch 3: plain "resolved" (real edge, powered).
  set.seed(51)
  Tn <- 40; v <- 0.075
  champ <- rnorm(Tn, 0, 0.01); rival <- champ
  idx <- sample(Tn, 3); rival[idx] <- rival[idx] + v
  check_disclosure(report(loss_panel(list(champ = 1 + champ, rival = 1 + rival))))

  # Branch 4: VERDICT itself errors ("not available for this panel", non-uniform weights) --
  # RESOLUTION must still print normally, disclosure included, with nothing broken by the
  # VERDICT-side error path.
  set.seed(1)
  L4 <- list(a = 1 + rnorm(10, 0, 0.1), b = 1.2 + rnorm(10, 0, 0.1))
  out4 <- report(loss_panel(L4, weights = c(5, rep(1, 9))))
  expect_match(out4, "^VERDICT: not available for this panel")
  check_disclosure(out4)
})

test_that("report()'s static autocorrelation disclosure stays consistent with resolution_report()'s documented Assumption (anti-drift regression)", {
  # report()'s RESOLUTION disclosure is a hardcoded, unconditional string with nothing at runtime
  # tying it to resolution_report()'s own @section Assumption docs (R/resolution.R) -- the
  # canonical statement of the same assumption. If a future change to resolution_report()'s
  # Assumption text (e.g. a methodology change that adds a HAC correction, or drops/reworks the
  # "no autocorrelation" framing) isn't mirrored in report.R's hardcoded disclosure, the two would
  # silently drift apart with nothing to catch it. This test pins the core claim's wording in both
  # places so a future edit to either one that breaks the correspondence fails loudly here instead
  # of drifting unnoticed.
  # CRAN-SUBMISSION FIX (2026-11-18): this test reads R/report.R and R/resolution.R by walking up
  # from getwd() to the package's DESCRIPTION -- a check that only makes sense against this
  # package's own SOURCE tree during development. `R CMD check` (and a real CRAN check) runs tests
  # against the INSTALLED package in a check-directory layout with no R/ source files reachable
  # above tests/testthat at all, so find_pkg_root() below errored out there (confirmed directly: a
  # fresh `R CMD check --as-cran` failed with exactly this error, 0 ERRORs otherwise) -- not a
  # real regression, just this source-reading test run somewhere it cannot work. skip_on_cran()
  # degrades this correctly: it still runs under devtools::test()/devtools::check() (NOT_CRAN=true
  # in a dev session) where the anti-drift check is meaningful, but is skipped under a true CRAN
  # check, matching every other CRAN-safe test in this suite.
  testthat::skip_on_cran()
  find_pkg_root <- function(start) {
    d <- normalizePath(start)
    for (i in 1:10) {
      if (file.exists(file.path(d, "DESCRIPTION"))) return(d)
      parent <- dirname(d)
      if (identical(parent, d)) break
      d <- parent
    }
    stop("could not locate package root (no DESCRIPTION found above ", start, ")")
  }
  # ROBUST CRAN-SAFETY (2026-12-01): skip_on_cran() above does not skip under devtools::check()
  # (NOT_CRAN=true there), yet R CMD check runs the suite from an installed-package sandbox with no
  # source tree, so find_pkg_root() errored ("no DESCRIPTION found above .Rcheck/tests/testthat").
  # This is a dev-checkout-only doc-consistency check; skip it whenever the source is not locatable,
  # regardless of NOT_CRAN, instead of erroring.
  root <- tryCatch(find_pkg_root(getwd()),
    error = function(e) testthat::skip("package source not locatable (R CMD check sandbox); this doc-consistency check runs only from a dev checkout"))
  report_src <- paste(readLines(file.path(root, "R", "report.R"), warn = FALSE), collapse = "\n")
  resolution_src <- paste(readLines(file.path(root, "R", "resolution.R"), warn = FALSE), collapse = "\n")

  expect_match(report_src,
    "RESOLUTION assumes no autocorrelation in the per-period loss differential",
    fixed = TRUE)
  expect_match(report_src, "resolution_report's Assumption section", fixed = TRUE)

  # resolution_report()'s own @section Assumption roxygen block must still assert the SAME core
  # claim report.R's disclosure refers readers to.
  expect_match(resolution_src,
    "assume no autocorrelation in(\\s|#')+the(\\s|#')+per-period loss differential",
    perl = TRUE)
})

test_that("report()'s small-T/large-K .run_mcs_arch() warnings fire exactly once, not twice, per call (adversarial re-verification, 2026-11-18)", {
  # REGRESSION: report() calls .run_mcs_arch() directly for VERDICT, AND calls resolution_report()
  # (for R2/fragility_read), which itself calls identified() -> mcs_size() -> the SAME
  # .run_mcs_arch(), with matching T/K/w/alpha/seed. Any warning .run_mcs_arch() raises from T/K/
  # alpha alone (the small-T warning, the large-K warning) is therefore byte-for-byte identical on
  # both call sites. Without de-duplication a caller sees the identical warning printed twice for
  # one logical report() call, which reads as a duplicated/buggy warning rather than one risk
  # surfaced from two internal call sites. report.R's withCallingHandlers()/muffleWarning
  # collect-then-emit-unique block (around the two .run_mcs_arch()-reaching calls) is what prevents
  # this; pin it directly by counting raised warnings, not just checking the text appears.
  collect <- function(expr) {
    msgs <- character(0)
    withCallingHandlers(expr, warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    msgs
  }

  # Small-T: T/K well under the .SMALL_T_RATIO_WARN=10 threshold.
  L_small <- list(a = c(1, 1.1, 0.9, 1.2, 0.8), b = c(1000, 1001, 999, 1002, 998))
  msgs_small <- collect(invisible(report(loss_panel(L_small))))
  small_hits <- msgs_small[grepl("small-sample regime", msgs_small, fixed = TRUE)]
  expect_length(small_hits, 1)

  # Large-K: K > .LARGE_K_WARN_THRESHOLD=100, fed through the matrix-input mcs() entry point via
  # .run_mcs_arch() (identify.R) and resolution_report()'s internal identified() call, same way.
  set.seed(1)
  K <- 150; Tn <- 2000
  L_large <- stats::setNames(lapply(1:K, function(i) rnorm(Tn)), paste0("m", 1:K))
  msgs_large <- collect(invisible(report(loss_panel(L_large))))
  large_hits <- msgs_large[grepl("models -- the MCS::MCSprocedure", msgs_large, fixed = TRUE)]
  expect_length(large_hits, 1)
})

test_that("report() explains a resolved + Prop-2.2-certifies-non-significance panel instead of printing a bare, unqualified contradiction (5-lens round, 2026-11-18)", {
  # REGRESSION: RESOLUTION's "resolved" and PIVOT's "certifies non-significance" can co-occur on
  # the identical rival pair (different variance conventions/critical values -- see R/report.R),
  # but PIVOT printed nothing connecting the two, reading as a flat self-contradiction.
  skip_on_cran()
  # This panel sits exactly on the identified / not-identified MCS boundary (so the explanation
  # branch fires). The documented sub-1e-12 Student-t / normal critical-value difference (qt/qnorm
  # round the last bit differently across platforms) can flip that boundary decision -- identified
  # on this reference build, MCS size 2 on win-builder Windows -- which changes which report branch
  # prints. This asserts on report TEXT, not a numeric result, so run it on the reference platform
  # and skip it on CRAN's heterogeneous machines rather than chase a platform-portable boundary panel.
  set.seed(51)
  Tn <- 40
  v <- 0.075
  champ <- rnorm(Tn, 0, 0.01)
  rival <- champ
  idx <- sample(Tn, 3)
  rival[idx] <- rival[idx] + v
  panel <- loss_panel(list(champ = 1 + champ, rival = 1 + rival))
  out <- report(panel)
  expect_match(out, "certifies non-significance")
  expect_match(out, "not a contradiction")
})

test_that("PIVOT prints Date labels at the panel's own cadence (daily -> full date, monthly -> %Y-%m)", {
  # REGRESSION: .fmt_label() always used "%Y-%m", so on a DAILY panel PIVOT named a pivotal day by
  # its month only ("2024-03") -- and switched to full dates only when two pivotal days happened to
  # share a month.
  pivot_line <- function(p) {
    lines <- strsplit(suppressWarnings(report(p)), "\n")[[1]]
    lines[grepl("k[*]=", lines)]
  }
  set.seed(1); T <- 60
  a <- rnorm(T, 1, .1); b <- a - 0.02; b[c(17, 40)] <- b[c(17, 40)] + 3
  L <- list(a = a, b = b, c = rnorm(T, 1.5, .1))
  daily <- as.Date("2024-03-01") + 0:(T - 1)
  expect_match(pivot_line(loss_panel(L, labels = daily)), "k[*]=2 of 60 periods \\(2024-03-17, 2024-04-09\\)")
  monthly <- seq(as.Date("2019-01-01"), by = "month", length.out = T)
  expect_match(pivot_line(loss_panel(L, labels = monthly)), "\\(2020-05, 2022-04\\)")
  hourly <- as.POSIXct("2024-03-01 00:00", tz = "UTC") + 3600 * (0:(T - 1))
  expect_match(pivot_line(loss_panel(L, labels = hourly)), "\\(2024-03-01 16:00, 2024-03-02 15:00\\)")
  # k* > 5 branch ("largest single contributor") uses the same cadence rule
  set.seed(4); a2 <- rnorm(T, 1, .05); b2 <- a2 - 0.01; b2[seq(5, 55, by = 5)] <- b2[seq(5, 55, by = 5)] + 0.2
  p_big <- loss_panel(list(a = a2, b = b2, c = rnorm(T, 1.9, .05)), labels = daily)
  expect_gt(decision_breakdown(p_big)$k, 5)
  expect_match(pivot_line(p_big), "largest single contributor: 2024-0[3-4]-[0-9]{2}\\)")
})
