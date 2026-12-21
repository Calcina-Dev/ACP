library(readxl)

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"
prod_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_2026.xlsx"

cat("=== VERIFICACIÓN ARCHIVOS ===\n")
cat("1. Archivo de Producción:", prod_file, "\n")
cat("   Existe:", file.exists(prod_file), "\n")
cat("   Tamaño:", round(file.info(prod_file)$size / 1024^2, 2), "MB\n")
cat("   Última modificación:", format(file.info(prod_file)$mtime), "\n\n")

cat("2. Archivo de Test:", test_file, "\n")
cat("   Existe:", file.exists(test_file), "\n")
cat("   Tamaño:", round(file.info(test_file)$size / 1024^2, 2), "MB\n")
cat("   Última modificación:", format(file.info(test_file)$mtime), "\n\n")

cat("3. Columnas en Hoja BD de Archivo Test (34 cols):\n")
cols_test <- names(read_excel(test_file, sheet = "BD", n_max = 1))
print(cols_test)
cat("   Total columnas:", length(cols_test), "\n")

cat("4. Filas actuales en BD de Archivo Test:\n")
# read sample to confirm
df_tail <- read_excel(test_file, sheet = "BD", skip = 100235, n_max = 10)
names(df_tail) <- cols_test
print(df_tail[, c("Año", "Semana", "Dia", "Fecha", "DNI", "Nombres", "Modulo", "Valvula", "Tipo de Evaluación", "TOTAL ORGANOS")])
