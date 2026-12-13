library(gnafr, lib.loc = "C:/temp/claude_pli/lib_dev"); library(data.table)
con <- gnaf_connect("C:/temp/claude_pli/gnaf_only.duckdb", read_only = TRUE)
x <- setDT(DBI::dbGetQuery(con, "
  SELECT * FROM (SELECT * FROM gnaf_addresses
                 WHERE alias_type IS NULL AND source = 'gnaf' AND address_label IS NOT NULL)
  USING SAMPLE 700000 ROWS (reservoir, 20261213)"))
gnaf_disconnect(con)
setorder(x, address_detail_pid)
x[, piece := (seq_len(.N) - 1L) %/% 20000L + 1L]
saveRDS(x, "C:/temp/claude_pli/bench19/sample_700k.rds")
cat(nrow(x), "rows,", max(x$piece), "pieces\n")
