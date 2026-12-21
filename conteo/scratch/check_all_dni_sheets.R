source("d:/ACP/conteo/programaciones_engine.R")
archivos_candidatos <- c(
  RUTA_ONEDRIVE_LOCAL,
  file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 46.xlsx"),
  file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 45.xlsx"),
  file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 44.xlsx")
)

for (f in archivos_candidatos) {
  cat("\nArchivo:", f, "Existe:", file.exists(f), "\n")
  if (file.exists(f)) {
    shs <- readxl::excel_sheets(f)
    if ("DNI" %in% shs) {
      d <- suppressMessages(readxl::read_excel(f, sheet = "DNI", n_max = 5))
      cat("Cols in DNI sheet:\n")
      print(colnames(d))
    } else {
      cat("No DNI sheet. Sheets:", paste(shs[1:min(5, length(shs))], collapse=", "), "\n")
    }
  }
}
