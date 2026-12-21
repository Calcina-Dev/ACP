dir_path <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta"
cat("Dir exists:", dir.exists(dir_path), "\n")
files <- list.files(dir_path, full.names = TRUE)
print(basename(files))

# Find the Conteo de Fruta file
prod_file <- grep("Conteo.*Fruta.*2026", files, value = TRUE, ignore.case = TRUE)
cat("Production file found:", prod_file, "\n")

if (length(prod_file) > 0) {
  shs <- readxl::excel_sheets(prod_file[1])
  cat("Sheets in prod file:", paste(shs, collapse = ", "), "\n")
  
  if ("BD" %in% shs) {
    df_bd <- readxl::read_excel(prod_file[1], sheet = "BD", n_max = 5)
    cat("Columns in sheet BD (", ncol(df_bd), "columns ):\n")
    print(colnames(df_bd))
    cat("\nData types and sample row:\n")
    print(glimpse(df_bd))
  }
}
