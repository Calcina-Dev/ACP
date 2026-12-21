source("d:/ACP/conteo/programaciones_engine.R")

# Test parsing with updated logic
m_dni <- obtener_master_dni()
cat("Master DNI:", nrow(m_dni), "filas\n")

df_p47 <- parse_archivo_programacion_con_colores(RUTA_ONEDRIVE_LOCAL, semana_override = 47L, master_dni = m_dni)
cat("Programacion Sem 47:", nrow(df_p47), "filas\n")
cat("Columns in df_p47:\n")
print(colnames(df_p47))

cat("\nSummary of Equipo in Sem 47:\n")
if ("Equipo" %in% names(df_p47)) {
  print(table(df_p47$Equipo, useNA = "always"))
  print(table(df_p47$Tiene_Equipo, useNA = "always"))
} else {
  cat("Equipo NOT in df_p47\n")
}
