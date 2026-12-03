.ev_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
D <- commandArgs(TRUE)[1]  # folder holding cases.bin and expected.bin from gen_cases.py
source(file.path(.ev_dir, "gge.R"))
con <- file(file.path(D, "cases.bin"), "rb"); k <- readBin(con, "integer", 1, size = 8)
cases <- vector("list", k); for (i in seq_len(k)) { n <- readBin(con, "integer", 1, size = 8); cases[[i]] <- readBin(con, "double", n, size = 8, endian = "little") }
close(con); exp <- readBin(file.path(D, "expected.bin"), "double", k, size = 8, endian = "little")
same <- function(a, b) identical(a, b, num.eq = FALSE)
for (cf in 0:2) for (be in c(0L, -8L)) { bad <- sum(!mapply(function(x, e) same(.xsum_ee(x, cf, be), e), cases, exp)); cat("R cf", cf, "betaexp", be, "wrong", bad, "\n") }
