source("d:/ACP/conteo/programaciones_engine.R")

cat("RUTA_CONTEO_CACHE_RDS:", RUTA_CONTEO_CACHE_RDS, "Exists:", file.exists(RUTA_CONTEO_CACHE_RDS), "\n")
if (file.exists(RUTA_CONTEO_CACHE_RDS)) {
  t0 <- Sys.time()
  cache <- readRDS(RUTA_CONTEO_CACHE_RDS)
  cat("Read RDS took:", round(difftime(Sys.time(), t0, units = "secs"), 3), "seconds\n")
  cat("Rows in cache:", nrow(cache), "Cols:", ncol(cache), "\n")
  cat("Names:", paste(names(cache), collapse = ", "), "\n")
  print(head(cache, 2))
}
