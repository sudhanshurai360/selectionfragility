# Compute R outputs for a panels file using sf_parity.R.
# Usage: Rscript run_compute.R <R package source dir> <panels.json[.gz]> <out.json>
args <- commandArgs(TRUE)
suppressMessages(devtools::load_all(args[1], quiet = TRUE))
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "sf_parity.R"))
con <- if (grepl("[.]gz$", args[2])) gzfile(args[2]) else file(args[2])
panels <- jsonlite::fromJSON(readLines(con, warn = FALSE), simplifyVector = FALSE); close(con)
if (!is.null(panels$panels)) panels <- panels$panels
out <- lapply(panels, sf_parity_compute)
jsonlite::write_json(out, args[3], auto_unbox = TRUE, digits = I(17), null = "null", na = "string")
cat("R computed", length(out), "panels\n")
