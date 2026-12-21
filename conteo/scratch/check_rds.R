p <- readRDS("d:/ACP/conteo/programaciones_consolidadas.rds")
cat("Class:", class(p), "\n")
if (is.list(p) && !is.data.frame(p)) {
  cat("Names of list:", names(p), "\n")
  for (n in names(p)) cat("  ", n, ":", class(p[[n]]), nrow(p[[n]]), "\n")
} else {
  cat("Rows:", nrow(p), "\n")
}
