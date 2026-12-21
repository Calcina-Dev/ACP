# ==============================================================================
# 02_auditoria_y_correccion.R
# Flujo en 2 pasos:
# Paso 1) Ajustar los IDs de la fuente (escala 1..9) a la escala oficial 0..8
#         (id_estado_escala = id_orig - 1, donde 0 = Boton Floral ... 8 = Baya Cosechable).
# Paso 2) Identificar y corregir:
#    - COINCIDE: ID ajustado y Descripción coinciden con la base 0..8.
#    - ERROR_DIGITACION: tiene ID y Descripción pero NO coinciden tras ajustar
#      a la escala 0..8 -> NO se corrige, se conserva para revisión.
#    - SIN_ID: solo tiene Descripción válida -> se agrega el código oficial (0..8).
#    - SIN_DESCRIPCION: solo tiene ID válido en 0..8 -> se agrega la Descripción oficial.
#    - SIN_ID_Y_SIN_DESCRIPCION / ID fuera de rango sin Descripción -> no corregible.
# ==============================================================================

auditar_y_corregir_estados <- function(df, catalogo = CATALOGO_ESTADOS) {
  catalogo_lookup <- catalogo %>%
    dplyr::mutate(desc_key = normalizar_texto(descripcion_oficial))

  # Limpiar literales "NULL", "" y espacios a NA
  limpiar_campo <- function(x) {
    x <- trimws(as.character(x))
    x[x == "" | toupper(x) == "NULL" | toupper(x) == "NA"] <- NA_character_
    x
  }

  df_eval <- df %>%
    dplyr::mutate(
      color_orig = limpiar_campo(Color),
      Color = dplyr::if_else(
        !is.na(color_orig) & color_orig %in% names(MAPEO_COLORES),
        unname(MAPEO_COLORES[color_orig]),
        color_orig
      ),
      color_corregido = !is.na(color_orig) & color_orig %in% names(MAPEO_COLORES),
      id_estado_orig = limpiar_campo(`ID Estado Ciclo`),
      desc_estado_orig = limpiar_campo(`Descripción Estado Ciclo`),
      id_estado_num_orig = suppressWarnings(as.integer(id_estado_orig)),
      id_es_entero_valido = !is.na(id_estado_orig) &
        grepl("^-?[0-9]+$", id_estado_orig) &
        !is.na(id_estado_num_orig),
      # PASO 1: Ajustar ID fuente (1..9) a escala oficial (0..8)
      id_estado_escala = dplyr::if_else(
        id_es_entero_valido,
        id_estado_num_orig - 1L,
        NA_integer_
      ),
      desc_key = normalizar_texto(desc_estado_orig)
    ) %>%
    # Cruzar por descripción para obtener el ID oficial esperado (0..8)
    dplyr::left_join(
      catalogo_lookup %>%
        dplyr::select(
          desc_key,
          id_esperado_por_desc = id_oficial,
          desc_canonica_por_desc = descripcion_oficial
        ),
      by = "desc_key"
    ) %>%
    # Cruzar por ID ya ajustado a escala 0..8 para obtener la descripción oficial
    dplyr::left_join(
      catalogo_lookup %>%
        dplyr::select(
          id_oficial,
          desc_esperada_por_id = descripcion_oficial
        ),
      by = c("id_estado_escala" = "id_oficial")
    ) %>%
    dplyr::mutate(
      tiene_id = !is.na(id_estado_orig),
      tiene_desc = !is.na(desc_estado_orig),
      desc_en_catalogo = !is.na(id_esperado_por_desc),
      id_en_catalogo = id_es_entero_valido & !is.na(desc_esperada_por_id),

      # PASO 2: Diagnóstico DESPUÉS de ajustar IDs a la escala 0..8
      estado_auditoria = dplyr::case_when(
        !tiene_id & !tiene_desc ~ "SIN_ID_Y_SIN_DESCRIPCION",
        !tiene_id & tiene_desc & desc_en_catalogo ~ "SIN_ID",
        !tiene_id & tiene_desc & !desc_en_catalogo ~ "SIN_ID_Y_DESC_NO_RECONOCIDA",
        tiene_id & !tiene_desc & id_en_catalogo ~ "SIN_DESCRIPCION",
        tiene_id & !tiene_desc & !id_en_catalogo ~ "SIN_DESCRIPCION_Y_ID_FUERA_DE_RANGO",
        tiene_id & tiene_desc & !desc_en_catalogo ~ "ERROR_DIGITACION",
        tiene_id & tiene_desc & id_es_entero_valido & id_estado_escala == id_esperado_por_desc ~ "COINCIDE",
        TRUE ~ "ERROR_DIGITACION"
      ),

      # Regla de corrección:
      # - COINCIDE -> mantiene ID en escala 0..8 y descripción canónica
      # - SIN_ID (solo tiene descripción válida) -> agrega el código oficial (0..8)
      # - SIN_DESCRIPCION (solo tiene ID ajustado válido 0..8) -> agrega la descripción oficial
      # - ERROR_DIGITACION (tiene ambos y no coinciden) -> NO se corrige
      id_estado_final = dplyr::case_when(
        estado_auditoria == "COINCIDE" ~ id_estado_escala,
        estado_auditoria == "SIN_ID" ~ id_esperado_por_desc,
        estado_auditoria == "SIN_DESCRIPCION" ~ id_estado_escala,
        TRUE ~ id_estado_escala
      ),
      desc_estado_final = dplyr::case_when(
        estado_auditoria == "COINCIDE" ~ desc_canonica_por_desc,
        estado_auditoria == "SIN_ID" ~ desc_canonica_por_desc,
        estado_auditoria == "SIN_DESCRIPCION" ~ desc_esperada_por_id,
        TRUE ~ desc_estado_orig
      ),
      accion_correccion = dplyr::case_when(
        estado_auditoria == "COINCIDE" ~ "AJUSTADO_A_ESCALA_0_8_OK",
        estado_auditoria == "SIN_ID" ~ "CORREGIDO_ID_DESDE_DESCRIPCION",
        estado_auditoria == "SIN_DESCRIPCION" ~ "CORREGIDO_DESC_DESDE_ID",
        estado_auditoria == "ERROR_DIGITACION" ~ "NO_CORREGIDO_ERROR_DIGITACION",
        estado_auditoria == "SIN_ID_Y_SIN_DESCRIPCION" ~ "NO_CORREGIBLE_SIN_DATOS",
        estado_auditoria == "SIN_DESCRIPCION_Y_ID_FUERA_DE_RANGO" ~ "NO_CORREGIBLE_ID_FUERA_DE_RANGO",
        TRUE ~ "NO_CORREGIBLE_DESC_NO_RECONOCIDA"
      ),
      fue_corregido = estado_auditoria %in% c("SIN_ID", "SIN_DESCRIPCION"),
      es_error_digitacion = estado_auditoria == "ERROR_DIGITACION",
      es_valido = estado_auditoria %in% c("COINCIDE", "SIN_ID", "SIN_DESCRIPCION"),

      # Actualizar columnas principales con el resultado final
      `ID Estado Ciclo` = id_estado_final,
      `Descripción Estado Ciclo` = desc_estado_final
    ) %>%
    dplyr::select(
      -id_estado_num_orig,
      -id_es_entero_valido,
      -id_estado_escala,
      -desc_key,
      -id_esperado_por_desc,
      -desc_canonica_por_desc,
      -desc_esperada_por_id,
      -tiene_id,
      -tiene_desc,
      -desc_en_catalogo,
      -id_en_catalogo,
      -id_estado_final,
      -desc_estado_final
    )

  # Tablas resumen de auditoría
  resumen_auditoria <- df_eval %>%
    dplyr::count(estado_auditoria, accion_correccion, name = "filas") %>%
    dplyr::mutate(porcentaje = round(100 * filas / sum(filas), 2)) %>%
    dplyr::arrange(dplyr::desc(filas))

  detalle_combinaciones <- df_eval %>%
    dplyr::count(
      estado_auditoria,
      id_estado_orig,
      desc_estado_orig,
      id_final = `ID Estado Ciclo`,
      desc_final = `Descripción Estado Ciclo`,
      accion_correccion,
      name = "filas"
    ) %>%
    dplyr::arrange(estado_auditoria, dplyr::desc(filas))

  resumen_lotes_no_estandar <- df_eval %>%
    dplyr::filter(!lote_formato_valido) %>%
    dplyr::count(Lote, name = "filas") %>%
    dplyr::arrange(dplyr::desc(filas))

  # Resumen de estadios únicamente para registros válidos (COINCIDE + corregidos)
  resumen_final_estadios <- df_eval %>%
    dplyr::filter(es_valido) %>%
    dplyr::count(`ID Estado Ciclo`, `Descripción Estado Ciclo`, name = "filas") %>%
    dplyr::mutate(porcentaje_validos = round(100 * filas / sum(filas), 2)) %>%
    dplyr::arrange(`ID Estado Ciclo`)

  list(
    datos = df_eval,
    resumen_auditoria = resumen_auditoria,
    detalle_combinaciones = detalle_combinaciones,
    resumen_lotes_no_estandar = resumen_lotes_no_estandar,
    resumen_final_estadios = resumen_final_estadios
  )
}
