library(readxl)

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"
df_bd <- read_excel(test_file, sheet = "BD", n_max = 20)

cat("Columns and classes in sheet BD:\n")
for (col in names(df_bd)) {
  val <- df_bd[[col]][1]
  cat(sprintf("%-25s | Class: %-10s | Example: %s\n", col, class(df_bd[[col]])[1], as.character(val)))
}
