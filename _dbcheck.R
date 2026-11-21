.libPaths(c("renv/library/windows/R-4.5/x86_64-w64-mingw32", .libPaths()))
con <- DBI::dbConnect(duckdb::duckdb(), "data/malaria.duckdb", read_only = TRUE)
n <- DBI::dbGetQuery(con, paste(
  "SELECT COUNT(*) AS n FROM cas_paludisme c",
  "LEFT JOIN ref_districts r ON c.district_id = r.district_id",
  "WHERE c.date BETWEEN '1900-01-01' AND '2100-12-31' AND c.valide = TRUE"))$n
cat("requeter_cas renverrait:", n, "lignes\n")
DBI::dbDisconnect(con, shutdown = TRUE)
