source("d:/ACP/conteo/programaciones_engine.R")
master_dni <- obtener_master_dni()
cat("Master DNI:", nrow(master_dni), "filas\n")

df_p47 <- parse_archivo_programacion_con_colores(RUTA_ONEDRIVE_LOCAL, semana_override = 47L, master_dni = master_dni)
cat("Semana 47:", nrow(df_p47), "\n")

f46 <- file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 46.xlsx")
df_p46 <- if (file.exists(f46)) parse_archivo_programacion_con_colores(f46, semana_override = 46L, master_dni = master_dni) else NULL
cat("Semana 46:", nrow(df_p46), "\n")

f45 <- file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 45.xlsx")
df_p45 <- if (file.exists(f45)) parse_archivo_programacion_con_colores(f45, semana_override = 45L, master_dni = master_dni) else NULL
cat("Semana 45:", nrow(df_p45), "\n")

f44 <- file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 44.xlsx")
df_p44 <- if (file.exists(f44)) parse_archivo_programacion_con_colores(f44, semana_override = 44L, master_dni = master_dni) else NULL
cat("Semana 44:", nrow(df_p44), "\n")

data_all <- bind_rows(df_p47, df_p46, df_p45, df_p44) %>%
  arrange(desc(Semana_Num), Modulo, Turno, Valvula)

cache <- list(
  data = data_all,
  metadatos = tibble(Archivo = character(0)),
  resumen = list(
    ultima_sync = lubridate::now(tzone = "America/Lima"),
    total_filas = nrow(data_all),
    total_semanas = length(unique(data_all$Semana_Num)),
    total_trabajadores = length(unique(data_all$Trabajador))
  )
)

saveRDS(cache, RUTA_CACHE_RDS)
cat("Cache saved successfully!\n")
cat("Total rows:", nrow(data_all), "\n")
cat("Summary of Equipo in all data:\n")
print(table(data_all$Equipo, useNA = "always"))
