library(openxlsx)
source_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_2026.xlsx"
test_file   <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"

cat("Checking if test_file exists:", file.exists(test_file), "\n")
# Let's test copying if it does not exist
if (!file.exists(test_file)) {
  cat("Copying source_file to test_file...\n")
  t0 <- Sys.time()
  file.copy(source_file, test_file)
  cat("Copy took:", round(difftime(Sys.time(), t0, units = "secs"), 2), "seconds\n")
}

cat("Test file size in MB:", round(file.info(test_file)$size / 1024^2, 2), "MB\n")
