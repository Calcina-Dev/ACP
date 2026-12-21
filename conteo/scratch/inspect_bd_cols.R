library(dplyr)
prod_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_2026.xlsx"
df_bd <- suppressMessages(readxl::read_excel(prod_file, sheet = "BD", n_max = 10))

for (col in names(df_bd)) {
  vals <- df_bd[[col]]
  cat(sprintf("%-24s | Type: %-10s | Sample: %s\n", col, class(vals)[1], paste(head(as.character(vals), 3), collapse = ", ")))
}
