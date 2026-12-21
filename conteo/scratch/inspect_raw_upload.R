conteo_sample <- "d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx"
df_raw <- suppressMessages(readxl::read_excel(conteo_sample, skip = 1))
cat("Uploaded raw file cols (", ncol(df_raw), "cols ):\n")
print(colnames(df_raw))
