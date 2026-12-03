# Replay every shared case in R and write the outcomes (no per-case time limit; see run_cases.py).
# Usage: Rscript run_cases.R <R package source dir> <cases.json.gz> <out.json>
args <- commandArgs(TRUE)
suppressMessages(devtools::load_all(args[1], quiet = TRUE))
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "sf_cases.R"))
con <- gzfile(args[2]); cases <- jsonlite::fromJSON(readLines(con, warn = FALSE), simplifyVector = FALSE)$cases; close(con)
dir.create(dirname(args[3]), recursive = TRUE, showWarnings = FALSE)   # before the replay, not after it
t0 <- Sys.time()
out <- lapply(cases, function(case) {
  t <- Sys.time(); res <- sf_run_case(case)
  res$seconds <- round(as.numeric(difftime(Sys.time(), t, units = "secs")), 3)
  res
})
jsonlite::write_json(out, args[3], auto_unbox = TRUE, digits = I(17), null = "null", na = "string")
cat(sprintf("R replayed %d cases in %.0fs\n", length(out), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
