# Usage: Rscript hex_parse.R <dir holding pyhex.txt from hex_parse_gen.py>
x <- read.table(file.path(commandArgs(TRUE)[1], "pyhex.txt"), colClasses=c("integer","character"))
k <- x[[1]]; h <- x[[2]]
v <- as.numeric(h)
truth <- ldexp <- NULL
# exact doubling table
P2 <- numeric(2098); P2[1075] <- 1; for (i in 1076:2098) P2[i] <- P2[i-1]*2; for (i in 1074:1) P2[i] <- P2[i+1]/2
cat("python-hex parse == P2:", sum(mapply(function(a,b) identical(a,b,num.eq=FALSE), v, P2)), "of", length(v), "\n")
cat("2^k == P2:", sum(mapply(function(a,b) identical(a,b,num.eq=FALSE), 2^k, P2)), "\n")
p1 <- as.numeric(sprintf("0x1p%d", k))
bad <- k[!mapply(function(a,b) identical(a,b,num.eq=FALSE), p1, P2)]
cat("0x1pK misread:", length(bad), "range", range(bad), "zeros", sum(p1[k %in% bad]==0), "\n")
cat(R.version.string, R.version$platform, "\n")
