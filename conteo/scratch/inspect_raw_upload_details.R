library(readxl)

f_up <- "d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx"
df_up <- read_excel(f_up, n_max = 5)

cat("Uploaded file columns (", ncol(df_up), "):\n", sep = "")
for (col in names(df_up)) {
  val <- df_up[[col]][1]
  cat(sprintf("%-25s | Class: %-10s | Example: %s\n", col, class(df_up[[col]])[1], as.character(val)))
}
