f <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_2026.xlsx"
cat("File exists:", file.exists(f), "\n")
info <- file.info(f)
cat("Size in MB:", round(info$size / 1024^2, 2), "MB\n")
cat("openxlsx installed:", requireNamespace("openxlsx", quietly = TRUE), "\n")
cat("writexl installed:", requireNamespace("writexl", quietly = TRUE), "\n")
cat("readxl installed:", requireNamespace("readxl", quietly = TRUE), "\n")
