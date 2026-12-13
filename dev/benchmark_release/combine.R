library(data.table)
f <- sprintf("C:/temp/claude_pli/bench19/piece_%02d.csv", 1:35)
stopifnot(all(file.exists(f)))
x <- rbindlist(lapply(f, fread))
# Pieces in random order, so each batch size draws from all of Queensland.
set.seed(20261213); x <- x[sample(.N)]
fwrite(x, "C:/temp/claude_pli/bench19/inputs_700k.csv")
cat(nrow(x), "inputs,", uniqueN(x$truth_pid), "distinct addresses,", uniqueN(x$address), "distinct inputs\n")
