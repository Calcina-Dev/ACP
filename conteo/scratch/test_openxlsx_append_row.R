library(openxlsx)
library(readxl)

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"

cat("Testing openxlsx row append...\n")
t0 <- Sys.time()
wb <- loadWorkbook(test_file)
cat("loadWorkbook took:", round(difftime(Sys.time(), t0, units = "secs"), 2), "s\n")

# Row count from readxl or wb
t1 <- Sys.time()
# Let's check how many rows are in sheet BD
dims <- getSheetValues(wb, sheet = "BD")
cat("getSheetValues count or dimensions...\n")
# Or let's test openxlsx::writeData with startRow
