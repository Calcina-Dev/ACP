# ==============================================================================
# 03_exportar_resultados.R
# Exporta:
# 1) Reporte de auditoría en Excel (resúmenes + detalle de combinaciones + no corregibles)
# 2) Dataset completo corregido en RDS y CSV (más rápido y liviano para 371k filas)
# ==============================================================================

exportar_resultados <- function(resultado, dir_output = DIR_OUTPUT) {
  if (!dir.exists(dir_output)) {
    dir.create(dir_output, recursive = TRUE)
  }

  ruta_auditoria_xlsx <- file.path(dir_output, "auditoria_ciclos_maduracion.xlsx")
  ruta_corregido_rds <- file.path(dir_output, "ciclos_maduracion_corregido.rds")
  ruta_corregido_csv <- file.path(dir_output, "ciclos_maduracion_corregido.csv")

  # Registros con error de digitación (tienen ID y Descripción pero no coinciden con base 0..8)
  errores_digitacion <- resultado$datos %>%
    dplyr::filter(es_error_digitacion)

  # Otros registros no corregibles (sin ID ni Descripción, o ID fuera de rango sin Descripción)
  otros_no_corregibles <- resultado$datos %>%
    dplyr::filter(!es_valido & !es_error_digitacion)

  hojas_auditoria <- list(
    Catalogo_Oficial = CATALOGO_ESTADOS,
    Resumen_Auditoria = resultado$resumen_auditoria,
    Resumen_Estadios_Validos = resultado$resumen_final_estadios,
    Detalle_Combinaciones = resultado$detalle_combinaciones,
    Lotes_No_Estandar = resultado$resumen_lotes_no_estandar,
    Errores_Digitacion = errores_digitacion
  )

  # Si los demás no corregibles son <= 150,000 filas se incluyen también en el Excel
  if (nrow(otros_no_corregibles) <= 150000) {
    hojas_auditoria$Sin_Datos_o_ID_Invalido <- otros_no_corregibles
  }

  # Si el Excel está abierto por el usuario, usar un nombre alterno con marca de tiempo
  ruta_excel_final <- tryCatch({
    writexl::write_xlsx(hojas_auditoria, path = ruta_auditoria_xlsx)
    ruta_auditoria_xlsx
  }, error = function(e) {
    stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    ruta_alt <- file.path(dir_output, paste0("auditoria_ciclos_maduracion_", stamp, ".xlsx"))
    warning(
      "No se pudo sobrescribir ", basename(ruta_auditoria_xlsx),
      " (posiblemente abierto en Excel). Se guardó como: ", basename(ruta_alt)
    )
    writexl::write_xlsx(hojas_auditoria, path = ruta_alt)
    ruta_alt
  })

  saveRDS(resultado$datos, file = ruta_corregido_rds)
  readr::write_csv(resultado$datos, file = ruta_corregido_csv, na = "")

  message("Archivos exportados en: ", normalizePath(dir_output, winslash = "/"))
  message("  - Auditoría Excel:  ", basename(ruta_excel_final))
  message("  - Data corregida:   ", basename(ruta_corregido_rds))
  message("  - Data corregida:   ", basename(ruta_corregido_csv))

  invisible(list(
    auditoria_xlsx = ruta_excel_final,
    corregido_rds = ruta_corregido_rds,
    corregido_csv = ruta_corregido_csv
  ))
}
