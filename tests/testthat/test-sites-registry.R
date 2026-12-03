# The coverage registry parity/tools/sites.json lists every exported function and S3 method
# (parity/PARITY.md 8.7.5). A new export without an entry would silently escape the reduction scanner, the
# site oracle, panel capture and the H2 invariance test, so this test fails until the entry is added. The
# Python twin checks Python's exports against the same file. parity/ is not in the built package, so this
# skips under R CMD check.

test_that("the registry's R entries equal the namespace exports and S3 methods", {
  path <- testthat::test_path("..", "..", "parity", "tools", "sites.json")
  skip_if_not(file.exists(path), "parity tools not present")
  fns <- jsonlite::fromJSON(path, simplifyVector = FALSE)$functions
  registered <- sort(names(Filter(function(e) isTRUE(e$r), fns)))
  ns <- asNamespace("selectionfragility")
  s3 <- getNamespaceInfo(ns, "S3methods")
  exported <- sort(c(getNamespaceExports(ns), paste(s3[, 1], s3[, 2], sep = ".")))
  expect_identical(setdiff(exported, registered), character(0))
  expect_identical(setdiff(registered, exported), character(0))
})
