# ==============================================================================
# 04_deteccion_outliers.R
# Usa ÚNICAMENTE la data corregida y válida (es_valido == TRUE,
# lote_formato_valido == TRUE, !is.na(Color)) en 2 etapas secuenciales:
#
# ETAPA 1 — Nivel Órgano (picos puntuales y retrocesos reales, sin cascada):
#   Agrupa por (bloque, valvula, lote, Variedad, Color, ciclo_color, N° Muestra, organo)
#   ordenado por Fecha:
#   1a) PICO_ORGANO: pico puntual hacia arriba de 1 evaluación (ej. 3 -> 4 -> 3,
#       4 -> 7 -> 4 o inicio alto 3 -> 0) cuando después todo sigue normal
#       (sin confundirse con un valle puntual al día siguiente, ej. 5 -> 6 -> 3 -> 6).
#   1b) RETROCESO_ORGANO: evaluaciones no-pico donde el estadio cae respecto a la
#       última evaluación válida previa del mismo órgano (id < ultimo_id_sin_pico).
#
# ETAPA 2 — Análisis de la nube con outliers por (bloque, valvula, Variedad, Color):
#   Calcula la distribución diaria (mediana, Q1, Q3, IQR) sobre la nube limpia
#   (excluyendo picos y retrocesos de órgano) para detectar:
#   - ESTADIO_ATIPICO_EN_FECHA: fuera de Tukey [Q1 - 1.5*IQR, Q3 + 1.5*IQR] y |ID - mediana| >= 2
#   - REGISTRO_AISLADO_COLOR_FECHA: sub-ciclo con <= 3 filas en 1 sola fecha
# ==============================================================================

ultimo_valido_previo <- function(x) {
  n <- length(x)
  out <- rep(NA_integer_, n)
  cur <- NA_integer_
  for (i in seq_len(n)) {
    out[i] <- cur
    if (!is.na(x[i])) cur <- x[i]
  }
  out
}

detectar_outliers <- function(df_corregido,
                              gap_dias_ciclo = 30,
                              min_n_dia = 5,
                              min_diff_mediana = 2,
                              max_n_aislado = 3) {
  limpiar_id <- function(x) {
    x <- trimws(as.character(x))
    x[x == "" | toupper(x) == "NULL" | toupper(x) == "NA"] <- NA_character_
    x
  }

  # Filtrar únicamente data corregida válida con bloque/valvula/variedad/color
  df_validos <- df_corregido %>%
    dplyr::filter(
      es_valido,
      lote_formato_valido,
      !is.na(bloque),
      !is.na(valvula),
      !is.na(Variedad),
      !is.na(Color)
    ) %>%
    dplyr::mutate(
      muestra_limpia = limpiar_id(`N° Muestra`),
      organo_limpio = limpiar_id(`Órgano`),
      organo_fuente = dplyr::if_else(!is.na(organo_limpio), "ORGANO", "MUESTRA_POR_ORGANO_NULL"),
      organo_clave = dplyr::coalesce(organo_limpio, muestra_limpia)
    )

  # 1. Segmentar ciclos por (bloque, valvula, Variedad, Color) según brechas > gap_dias_ciclo
  fechas_ciclo <- df_validos %>%
    dplyr::distinct(bloque, valvula, Variedad, Color, Fecha) %>%
    dplyr::arrange(bloque, valvula, Variedad, Color, Fecha) %>%
    dplyr::group_by(bloque, valvula, Variedad, Color) %>%
    dplyr::mutate(
      dias_desde_anterior = as.numeric(Fecha - dplyr::lag(Fecha)),
      nuevo_ciclo = dplyr::if_else(
        is.na(dias_desde_anterior) | dias_desde_anterior > gap_dias_ciclo,
        1L, 0L
      ),
      ciclo_color = cumsum(nuevo_ciclo)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(bloque, valvula, Variedad, Color, Fecha, ciclo_color)

  # 2. ETAPA 1: Seguimiento hasta Órgano -> PICO_ORGANO primero, luego RETROCESO_ORGANO
  df_organo <- df_validos %>%
    dplyr::left_join(
      fechas_ciclo,
      by = c("bloque", "valvula", "Variedad", "Color", "Fecha")
    ) %>%
    dplyr::arrange(
      bloque, valvula, lote, Variedad, Color, ciclo_color,
      muestra_limpia, organo_clave, Fecha, row_id
    ) %>%
    dplyr::group_by(
      bloque, valvula, lote, Variedad, Color, ciclo_color,
      muestra_limpia, organo_clave
    ) %>%
    dplyr::mutate(
      n_eval_organo = dplyr::n(),
      fecha_organo_ant = dplyr::lag(Fecha),
      id_organo_ant = dplyr::lag(`ID Estado Ciclo`),
      id_organo_sig = dplyr::lead(`ID Estado Ciclo`),
      id_organo_sig2 = dplyr::lead(`ID Estado Ciclo`, 2L),
      es_valle_sig = !is.na(id_organo_sig) & !is.na(id_organo_sig2) &
        (id_organo_sig < `ID Estado Ciclo`) & (id_organo_sig < id_organo_sig2),
      # 1a) Pico puntual de 1 evaluación (ej. 3->4->3, 4->7->4 o inicio alto 3->0)
      es_pico_organo = (
        (!is.na(id_organo_ant) & !is.na(id_organo_sig) &
          `ID Estado Ciclo` > id_organo_ant & `ID Estado Ciclo` > id_organo_sig) |
        (is.na(id_organo_ant) & !is.na(id_organo_sig) &
          `ID Estado Ciclo` > id_organo_sig)
      ) & !es_valle_sig,
      # 1b) Retroceso real respecto al último estadio válido (excluyendo picos)
      id_sin_pico = dplyr::if_else(es_pico_organo, NA_integer_, `ID Estado Ciclo`),
      id_organo_ant_valido = ultimo_valido_previo(id_sin_pico),
      es_retroceso_organo = !es_pico_organo &
        !is.na(id_organo_ant_valido) &
        (`ID Estado Ciclo` < id_organo_ant_valido),
      es_anomalia_organo = es_pico_organo | es_retroceso_organo,
      caida_organo = dplyr::if_else(
        es_retroceso_organo,
        `ID Estado Ciclo` - id_organo_ant_valido,
        0L
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-id_organo_sig2, -es_valle_sig, -id_sin_pico)

  # 3. ETAPA 2: Análisis de la nube con outliers (calculando estadísticos sin anomalías de órgano)
  stats_dia <- df_organo %>%
    dplyr::filter(!es_anomalia_organo) %>%
    dplyr::group_by(bloque, valvula, Variedad, Color, ciclo_color, Fecha) %>%
    dplyr::summarise(
      n_dia = dplyr::n(),
      q1_dia = as.numeric(stats::quantile(`ID Estado Ciclo`, probs = 0.25, na.rm = TRUE)),
      mediana_dia = stats::median(`ID Estado Ciclo`, na.rm = TRUE),
      q3_dia = as.numeric(stats::quantile(`ID Estado Ciclo`, probs = 0.75, na.rm = TRUE)),
      iqr_dia = q3_dia - q1_dia,
      lim_inf_dia = q1_dia - 1.5 * iqr_dia,
      lim_sup_dia = q3_dia + 1.5 * iqr_dia,
      .groups = "drop"
    )

  df_eval <- df_organo %>%
    dplyr::group_by(bloque, valvula, Variedad, Color, ciclo_color) %>%
    dplyr::mutate(
      n_ciclo = dplyr::n(),
      n_fechas_ciclo = dplyr::n_distinct(Fecha),
      outlier_registro_aislado = (n_ciclo <= max_n_aislado) & (n_fechas_ciclo == 1L)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::left_join(
      stats_dia,
      by = c("bloque", "valvula", "Variedad", "Color", "ciclo_color", "Fecha")
    ) %>%
    dplyr::mutate(
      desviacion_mediana = `ID Estado Ciclo` - mediana_dia,
      outlier_estadio_dia = !es_anomalia_organo &
        !outlier_registro_aislado &
        !is.na(n_dia) &
        (n_dia >= min_n_dia) &
        (`ID Estado Ciclo` < lim_inf_dia | `ID Estado Ciclo` > lim_sup_dia) &
        (abs(desviacion_mediana) >= min_diff_mediana),
      es_outlier = outlier_estadio_dia | outlier_registro_aislado,
      es_anomalia = es_anomalia_organo | es_outlier,
      subtipo_retroceso_organo = dplyr::case_when(
        es_pico_organo ~ "PICO_PUNTUAL",
        es_retroceso_organo ~ "CAIDA_ESTADIO",
        TRUE ~ NA_character_
      ),
      tipo_anomalia = dplyr::case_when(
        outlier_registro_aislado ~ "REGISTRO_AISLADO_COLOR_FECHA",
        es_anomalia_organo ~ "RETROCESO_ORGANO",
        outlier_estadio_dia ~ "ESTADIO_ATIPICO_EN_FECHA",
        TRUE ~ "NORMAL"
      )
    ) %>%
    dplyr::arrange(row_id)

  # Tablas resumen
  resumen_anomalias <- df_eval %>%
    dplyr::count(tipo_anomalia, name = "filas") %>%
    dplyr::mutate(porcentaje = round(100 * filas / sum(filas), 2)) %>%
    dplyr::arrange(dplyr::desc(filas))

  resumen_organo_fuente <- df_eval %>%
    dplyr::filter(es_anomalia_organo) %>%
    dplyr::count(subtipo_retroceso_organo, organo_fuente, name = "filas") %>%
    dplyr::arrange(subtipo_retroceso_organo, dplyr::desc(filas))

  resumen_por_grupo <- df_eval %>%
    dplyr::group_by(bloque, valvula, Variedad, Color, ciclo_color) %>%
    dplyr::summarise(
      fecha_inicio = min(Fecha, na.rm = TRUE),
      fecha_fin = max(Fecha, na.rm = TRUE),
      n_fechas = dplyr::n_distinct(Fecha),
      n_organos = dplyr::n_distinct(paste(lote, muestra_limpia, organo_clave, sep = "_")),
      filas_totales = dplyr::n(),
      retrocesos_organo = sum(es_anomalia_organo, na.rm = TRUE),
      picos_organo = sum(es_pico_organo, na.rm = TRUE),
      caidas_organo = sum(es_retroceso_organo, na.rm = TRUE),
      outliers_estadio = sum(outlier_estadio_dia, na.rm = TRUE),
      outliers_aislados = sum(outlier_registro_aislado, na.rm = TRUE),
      anomalias_totales = sum(es_anomalia, na.rm = TRUE),
      pct_anomalias = round(100 * anomalias_totales / filas_totales, 2),
      .groups = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(anomalias_totales), bloque, valvula, Variedad, Color, ciclo_color)

  detalle_retrocesos_organo <- df_eval %>%
    dplyr::filter(es_anomalia_organo) %>%
    dplyr::select(
      row_id, Fecha, fecha_organo_ant, bloque, valvula, lote, Variedad, Color, ciclo_color,
      `N° Muestra`, `Órgano`, organo_clave, organo_fuente,
      subtipo_retroceso_organo,
      id_organo_ant, id_organo_ant_valido,
      `ID Estado Ciclo`, `Descripción Estado Ciclo`,
      id_organo_sig, caida_organo
    ) %>%
    dplyr::arrange(bloque, valvula, lote, Variedad, Color, ciclo_color, organo_clave, Fecha)

  detalle_outliers_estadio <- df_eval %>%
    dplyr::filter(outlier_estadio_dia) %>%
    dplyr::select(
      row_id, Fecha, bloque, valvula, lote, Variedad, Color, color_orig, ciclo_color,
      `N° Muestra`, `Órgano`, organo_clave,
      `ID Estado Ciclo`, `Descripción Estado Ciclo`,
      mediana_dia, q1_dia, q3_dia, desviacion_mediana, n_dia
    ) %>%
    dplyr::arrange(bloque, valvula, Variedad, Color, Fecha, dplyr::desc(abs(desviacion_mediana)))

  detalle_registros_aislados <- df_eval %>%
    dplyr::filter(outlier_registro_aislado) %>%
    dplyr::select(
      row_id, Fecha, bloque, valvula, lote, Variedad, Color, color_orig, ciclo_color,
      `N° Muestra`, `Órgano`, `ID Estado Ciclo`, `Descripción Estado Ciclo`,
      n_ciclo, n_fechas_ciclo
    ) %>%
    dplyr::arrange(bloque, valvula, Variedad, Color, Fecha)

  list(
    datos_validos = df_eval,
    resumen_anomalias = resumen_anomalias,
    resumen_retrocesos_fuente = resumen_organo_fuente,
    resumen_por_grupo = resumen_por_grupo,
    detalle_retrocesos_organo = detalle_retrocesos_organo,
    detalle_outliers_estadio = detalle_outliers_estadio,
    detalle_registros_aislados = detalle_registros_aislados
  )
}

exportar_outliers <- function(res_outliers, dir_output = DIR_OUTPUT) {
  if (!dir.exists(dir_output)) {
    dir.create(dir_output, recursive = TRUE)
  }

  ruta_xlsx <- file.path(dir_output, "outliers_ciclos_maduracion.xlsx")
  ruta_rds <- file.path(dir_output, "ciclos_maduracion_validos_outliers.rds")
  ruta_csv <- file.path(dir_output, "ciclos_maduracion_validos_outliers.csv")

  hojas <- list(
    Resumen_Anomalias = res_outliers$resumen_anomalias,
    Resumen_Organo_Fuente = res_outliers$resumen_retrocesos_fuente,
    Resumen_Por_Grupo = res_outliers$resumen_por_grupo,
    Retrocesos_Organo = res_outliers$detalle_retrocesos_organo,
    Outliers_Estadio_Dia = res_outliers$detalle_outliers_estadio,
    Registros_Aislados = res_outliers$detalle_registros_aislados
  )

  ruta_xlsx_final <- tryCatch({
    writexl::write_xlsx(hojas, path = ruta_xlsx)
    ruta_xlsx
  }, error = function(e) {
    stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    ruta_alt <- file.path(dir_output, paste0("outliers_ciclos_maduracion_", stamp, ".xlsx"))
    warning(
      "No se pudo sobrescribir ", basename(ruta_xlsx),
      " (posiblemente abierto en Excel). Se guardó como: ", basename(ruta_alt)
    )
    writexl::write_xlsx(hojas, path = ruta_alt)
    ruta_alt
  })

  saveRDS(res_outliers$datos_validos, file = ruta_rds)
  readr::write_csv(res_outliers$datos_validos, file = ruta_csv, na = "")

  message("Resultados de picos, retrocesos y outliers exportados en: ", normalizePath(dir_output, winslash = "/"))
  message("  - Reporte Excel:    ", basename(ruta_xlsx_final))
  message("  - Válidos + flags:  ", basename(ruta_rds))
  message("  - Válidos + flags:  ", basename(ruta_csv))

  invisible(list(
    outliers_xlsx = ruta_xlsx_final,
    validos_rds = ruta_rds,
    validos_csv = ruta_csv
  ))
}

exportar_excel_final_limpio <- function(res_outliers,
                                        dir_output = DIR_OUTPUT,
                                        nombre_archivo = "Ciclos_de_maduracion_ACP_Arandano_2026_LIMPIO.xlsx") {
  if (!dir.exists(dir_output)) {
    dir.create(dir_output, recursive = TRUE)
  }

  limpiar_entero <- function(x) {
    x_chr <- trimws(as.character(x))
    x_chr[x_chr == "" | toupper(x_chr) == "NULL" | toupper(x_chr) == "NA"] <- NA_character_
    suppressWarnings(as.integer(x_chr))
  }

  df_limpio <- res_outliers$datos_validos %>%
    dplyr::filter(tipo_anomalia == "NORMAL") %>%
    dplyr::arrange(row_id) %>%
    dplyr::transmute(
      Fecha = Fecha,
      bloque = bloque,
      valvula = valvula,
      lote = lote,
      Lote = Lote,
      Cultivo = Cultivo,
      `Campaña` = `Campaña`,
      `N° Muestra` = limpiar_entero(`N° Muestra`),
      `N° Válvula` = limpiar_entero(`N° Válvula`),
      Variedad = Variedad,
      `Órgano` = limpiar_entero(`Órgano`),
      `ID Estado Ciclo` = as.integer(`ID Estado Ciclo`),
      `Descripción Estado Ciclo` = `Descripción Estado Ciclo`,
      Color = Color
    )

  ruta_xlsx <- file.path(dir_output, nombre_archivo)
  ruta_xlsx_final <- tryCatch({
    writexl::write_xlsx(list(Hoja1 = df_limpio), path = ruta_xlsx)
    ruta_xlsx
  }, error = function(e) {
    stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    ruta_alt <- file.path(
      dir_output,
      paste0("Ciclos_de_maduracion_ACP_Arandano_2026_LIMPIO_", stamp, ".xlsx")
    )
    warning(
      "No se pudo sobrescribir ", nombre_archivo,
      " (posiblemente abierto en Excel). Se guardó como: ", basename(ruta_alt)
    )
    writexl::write_xlsx(list(Hoja1 = df_limpio), path = ruta_alt)
    ruta_alt
  })

  message(sprintf(
    "Excel final limpio exportado: %s (%s filas, %d columnas en Hoja1)",
    basename(ruta_xlsx_final),
    format(nrow(df_limpio), big.mark = ","),
    ncol(df_limpio)
  ))

  invisible(ruta_xlsx_final)
}
