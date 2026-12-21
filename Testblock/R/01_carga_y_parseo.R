# ==============================================================================
# 01_carga_y_parseo.R
# Carga el Excel de ciclos de maduración y extrae bloque, valvula y lote
# desde la columna Lote (patrón esperado: B##V##L...)
# ==============================================================================

cargar_y_parsear_datos <- function(ruta_excel = RUTA_EXCEL_FUENTE,
                                   hoja = HOJA_EXCEL_FUENTE) {
  if (!file.exists(ruta_excel)) {
    stop("No se encontró el archivo fuente: ", ruta_excel)
  }

  message("Leyendo archivo: ", ruta_excel)
  df_raw <- readxl::read_excel(
    path = ruta_excel,
    sheet = hoja,
    col_types = "text"
  )

  # Convertir Fecha a tipo Date (soporta serial numérico de Excel y formato ISO)
  fecha_raw <- trimws(as.character(df_raw$Fecha))
  fecha_num <- suppressWarnings(as.numeric(fecha_raw))
  fecha_date <- dplyr::if_else(
    !is.na(fecha_num),
    as.Date(fecha_num, origin = "1899-12-30"),
    as.Date(fecha_raw, format = "%Y-%m-%d")
  )

  # Parsear columna Lote:
  # - bloque:  dos dígitos después de B (ej. B03V01L01 -> "03")
  # - valvula: V con los dígitos que le siguen (ej. B03V01L01 -> "V01")
  # - lote:    L y lo demás (ej. B03V01L01 -> "L01")
  lote_limpio <- trimws(as.character(df_raw$Lote))
  matches <- stringr::str_match(lote_limpio, "^B([0-9]{2})(V[0-9]+)(L.+)$")

  df_parsed <- df_raw %>%
    dplyr::mutate(
      row_id = dplyr::row_number(),
      Fecha = fecha_date,
      bloque = matches[, 2],
      valvula = matches[, 3],
      lote = matches[, 4],
      lote_formato_valido = !is.na(bloque) & !is.na(valvula) & !is.na(lote)
    ) %>%
    dplyr::relocate(row_id, .before = 1) %>%
    dplyr::relocate(bloque, valvula, lote, lote_formato_valido, .after = Lote)

  message(sprintf(
    "Filas cargadas: %s | Lotes con formato B##V##L...: %s | Formato no estándar: %s",
    format(nrow(df_parsed), big.mark = ","),
    format(sum(df_parsed$lote_formato_valido, na.rm = TRUE), big.mark = ","),
    format(sum(!df_parsed$lote_formato_valido, na.rm = TRUE), big.mark = ",")
  ))

  df_parsed
}
