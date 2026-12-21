excel_path <- "d:/ACP/conteo/PROGRAMACIONES_SEMANA_ACTUAL.xlsx"
cat("File exists:", file.exists(excel_path), "\n")
sheets <- readxl::excel_sheets(excel_path)
cat("Sheets found:\n")
print(sheets)

for (s in sheets) {
  cat("\n================ SHEET:", s, "================\n")
  tryCatch({
    df <- readxl::read_excel(excel_path, sheet = s, n_max = 10)
    print(head(colnames(df), 20))
    # look for equipo or dni
    cols_match <- grep("equipo|dni|personal|nombre", colnames(df), ignore.case = TRUE, value = TRUE)
    cat("Matching columns:", paste(cols_match, collapse=", "), "\n")
    if (length(cols_match) > 0) {
      print(head(df[, cols_match, drop=FALSE], 5))
    }
  }, error = function(e) {
    cat("Error reading sheet:", conditionMessage(e), "\n")
  })
}
