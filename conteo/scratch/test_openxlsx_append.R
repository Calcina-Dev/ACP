library(openxlsx)
library(readxl)

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"

cat("Reading sheet names...\n")
sheets <- excel_sheets(test_file)
cat("Sheets in workbook:", paste(sheets, collapse = ", "), "\n")

cat("Reading last 5 rows of sheet BD...\n")
t0 <- Sys.time()
# read sheet BD column names and row count
df_bd_sample <- read_excel(test_file, sheet = "BD", n_max = 10)
cat("Sheet BD cols:", ncol(df_bd_sample), "\n")
cat("Colnames:", paste(names(df_bd_sample), collapse = ", "), "\n")

cat("Testing loadWorkbook on 28MB file...\n")
t1 <- Sys.time()
wb <- loadWorkbook(test_file)
cat("loadWorkbook took:", round(difftime(Sys.time(), t1, units = "secs"), 2), "seconds\n")
