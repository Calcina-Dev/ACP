library(openxlsx)
library(readxl)

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"

cat("Checking row count in sheet BD via readxl...\n")
t0 <- Sys.time()
df_bd <- read_excel(test_file, sheet = "BD", col_types = "text")
cat("Read took:", round(difftime(Sys.time(), t0, units = "secs"), 2), "seconds\n")
cat("Total rows in BD:", nrow(df_bd), "\n")
cat("Sample of last 3 rows:\n")
print(tail(df_bd, 3))
