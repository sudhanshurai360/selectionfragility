# Generate the two input panels build_behaviour.py needs, written to parity/tools/inputs/:
#   special_panels.json  a panel where report() says "resolved" but VERDICT says "not identified"
#                        (found by a seeded search)
#   cert_panel.json      a panel where report() certifies non-significance (Prop. 2.2) next to a
#                        "resolved" read (the construction used in R's test-report.R)
# Usage: Rscript make_inputs.R <R package source dir>
args <- commandArgs(TRUE)
suppressMessages(devtools::load_all(args[1], quiet = TRUE))
out <- file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "inputs")
dir.create(out, showWarnings = FALSE)
found <- list()
set.seed(11)
for (i in 1:3000) {
  if (length(found) == 2) break
  T <- sample(c(30, 40, 60), 1); K <- sample(2:4, 1)
  base <- rnorm(T, 1, 0.3)
  L <- lapply(seq_len(K), function(k) round(base + rnorm(T, (k - 1) * runif(1, 0, 0.12), 0.25), 4))
  names(L) <- paste0("m", seq_len(K))
  p <- tryCatch(loss_panel(L), error = function(e) NULL, warning = function(w) NULL)
  if (is.null(p)) next
  txt <- suppressWarnings(unclass(report(p)))
  if (is.null(found$resolved_not_identified) && grepl("a powered edge over the binding rival alone", txt, fixed = TRUE))
    found$resolved_not_identified <- list(losses = L)
  if (is.null(found$cert_true) && grepl("not a contradiction", txt, fixed = TRUE))
    found$cert_true <- list(losses = L)
}
cat("found:", paste(names(found), collapse = ", "), "\n")
jsonlite::write_json(found, file.path(out, "special_panels.json"), digits = I(17), auto_unbox = TRUE)
set.seed(51); Tn <- 40; ch <- rnorm(Tn, 0, 0.01); rv <- ch; idx <- sample(Tn, 3); rv[idx] <- rv[idx] + 0.075
jsonlite::write_json(list(cert = list(champ = 1 + ch, rival = 1 + rv)), file.path(out, "cert_panel.json"),
                     digits = I(17), auto_unbox = TRUE)
