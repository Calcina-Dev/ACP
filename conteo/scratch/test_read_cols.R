library(openxlsx)
library(dplyr)

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"

cat("Testing openxlsx::readWorkbook with cols = c(4, 9, 10, 11, 13, 14)...\n")
t0 <- Sys.time()
df_keys <- openxlsx::readWorkbook(test_file, sheet = "BD", cols = c(4, 9, 10, 11, 13, 14))
cat("Read took:", round(difftime(Sys.time(), t0, units = "secs"), 2), "seconds\n")
cat("Rows:", nrow(df_keys), "Cols:", ncol(df_keys), "\n")
print(head(df_keys, 3))
