library(openxlsx)
library(readxl)

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"

cat("Testing loadWorkbook on Conteo_de_Fruta_test.xlsx...\n")
t0 <- Sys.time()
wb <- loadWorkbook(test_file)
cat("loadWorkbook took:", round(difftime(Sys.time(), t0, units = "secs"), 2), "seconds\n")

ws_idx <- which(wb$sheet_names == "BD")
cat("Sheet BD index:", ws_idx, "\n")
existing_rows <- max(wb$worksheets[[ws_idx]]$sheet_data$rows)
cat("Existing max row in sheet BD:", existing_rows, "\n")

# Let's see: saveWorkbook timing
cat("Testing saveWorkbook timing (without changes)...\n")
t1 <- Sys.time()
saveWorkbook(wb, test_file, overwrite = TRUE)
cat("saveWorkbook took:", round(difftime(Sys.time(), t1, units = "secs"), 2), "seconds\n")
