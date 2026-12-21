excel_path <- "d:/ACP/conteo/PROGRAMACIONES_SEMANA_ACTUAL.xlsx"
df_dni <- readxl::read_excel(excel_path, sheet = "DNI")
df_dni$DNI_str <- trimws(as.character(df_dni$DNI))
df_dni$Tiene_Equipo <- grepl("^s[ií]", trimws(tolower(as.character(df_dni$EQUIPO))))

cat("Total DNIs in sheet DNI:", nrow(df_dni), "\n")
cat("With equipment (TRUE):", sum(df_dni$Tiene_Equipo), "\n")
cat("Without equipment (FALSE):", sum(!df_dni$Tiene_Equipo), "\n")

# Check uploaded conteo
conteo_file <- "d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx"
if (file.exists(conteo_file)) {
  df_sub <- readxl::read_excel(conteo_file)
  dni_col <- grep("DNI", colnames(df_sub), ignore.case = TRUE, value = TRUE)[1]
  conteo_dnis <- unique(trimws(as.character(df_sub[[dni_col]])))
  cat("\nUnique DNIs in uploaded conteo:", length(conteo_dnis), "\n")
  cat("Matches in sheet DNI:", sum(conteo_dnis %in% df_dni$DNI_str), "/", length(conteo_dnis), "\n")
  missing_dnis <- conteo_dnis[!conteo_dnis %in% df_dni$DNI_str]
  if (length(missing_dnis) > 0) {
    cat("Sample missing DNIs:", head(missing_dnis, 5), "\n")
  }
}

# Check schedules
prog_rds <- "d:/ACP/conteo/programaciones_consolidadas.rds"
if (file.exists(prog_rds)) {
  df_p <- readRDS(prog_rds)
  prog_dnis <- unique(trimws(as.character(df_p$DNI_o_Codigo)))
  cat("\nUnique DNIs/codes in schedules:", length(prog_dnis), "\n")
  cat("Matches in sheet DNI:", sum(prog_dnis %in% df_dni$DNI_str), "/", length(prog_dnis), "\n")
}
