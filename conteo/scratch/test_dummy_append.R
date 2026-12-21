library(openxlsx)

dummy_path <- "d:/ACP/conteo/scratch/dummy.xlsx"
df1 <- data.frame(A = 1:5, B = c("a", "b", "c", "d", "e"))
write.xlsx(df1, dummy_path, sheetName = "BD")

wb <- loadWorkbook(dummy_path)
ws_idx <- which(wb$sheet_names == "BD")
cat("Worksheet names:", paste(wb$sheet_names, collapse = ", "), "\n")
cat("Sheet data class:", class(wb$worksheets[[ws_idx]]$sheet_data), "\n")
cat("Names in sheet_data:", paste(names(wb$worksheets[[ws_idx]]$sheet_data), collapse = ", "), "\n")
rows <- wb$worksheets[[ws_idx]]$sheet_data$rows
cat("Max row:", max(rows), "\n")

# Now append
df2 <- data.frame(A = 6:7, B = c("f", "g"))
start_r <- max(rows) + 1
writeData(wb, sheet = "BD", x = df2, startRow = start_r, colNames = FALSE)
saveWorkbook(wb, dummy_path, overwrite = TRUE)

df_check <- read.xlsx(dummy_path, sheet = "BD")
cat("After appending, rows in read.xlsx:", nrow(df_check), "\n")
print(df_check)
