# ==============================================================================
# ADAPTADOR KMZ SATELITAL (LEAFLET preferCanvas) PARA PAYLOAD DE ACTUALIZACIÓN SEMANAL
# Consume directamente payload_mapa de obtener_datos_mapa_semana() (Real y Ajustado)
# y pinta las 769 válvulas homologadas del KMZ con colores oficiales por día (Lun–Sáb).
# ==============================================================================

COLORES_DIA_KMZ_ACP <- c(
  "Lunes"     = "#EF4444",
  "Martes"    = "#0EA5E9",
  "Miércoles" = "#F97316",
  "Jueves"    = "#EAB308",
  "Viernes"   = "#22C55E",
  "Sábado"    = "#A855F7"
)

cargar_kmz_dashboard_general <- function(
    base_dir = "d:/ACP",
    app_dir  = "d:/ACP/Dashboard General"
) {
  t0 <- proc.time()[["elapsed"]]
  kmz_rds <- file.path(app_dir, "data", "kmz_compilado.rds")
  kmz_src <- file.path(base_dir, "Mapa_Sector_Modulo_Turno_Valvula_corregido.kmz.zip")
  valv_rds <- file.path(base_dir, "Rutas de Cosecha", "valvulas_normalizadas.rds")
  kmz_json <- file.path(app_dir, "www", "kmz_geometria.json")

  if (!file.exists(kmz_rds)) {
    kmz_obj <- compilar_kmz_acp(kmz_src, valv_rds, kmz_rds, kmz_json)
  } else {
    kmz_obj <- readRDS(kmz_rds)
  }
  t1 <- proc.time()[["elapsed"]]
  kmz_obj$benchmark$rds_load_ms <- round((t1 - t0) * 1000, 1)
  kmz_obj
}

# Normalizar cualquier código de válvula proveniente de payload_mapa al código KMZ desagregado y homologado
normalizar_codigo_payload_a_kmz <- function(cod_vec) {
  c_raw <- norm_codigo_valvula_acp(cod_vec)
  m <- regmatches(c_raw, regexec("^M([0-9]+(?:\\.[0-9]+)?)-T([0-9]+)-V([0-9]+)$", c_raw))
  out <- vapply(seq_along(c_raw), function(i) {
    parts <- m[[i]]
    if (length(parts) == 4) {
      mod_des <- normalizar_modulo_desagregado(parts[2], parts[3])
      paste0("M", mod_des, "-T", as.integer(parts[3]), "-V", as.integer(parts[4]))
    } else {
      c_raw[i]
    }
  }, character(1))
  homologar_codigo_mapa_acp(out)
}

construir_mapa_kmz_desde_payload <- function(kmz_obj, payload_mapa, modo_target = "real") {
  t0 <- proc.time()[["elapsed"]]
  sf_base <- kmz_obj$sf

  valv_list <- payload_mapa$valvulas
  ids_filt <- payload_mapa$ids_filtrados

  # Convertir lista de válvulas del payload en data.frame homologado al KMZ
  if (!is.null(valv_list) && length(valv_list) > 0) {
    get_v <- function(el, nm, def = 0) {
      v <- el[[nm]]
      if (is.null(v) || length(v) == 0 || is.na(v)) def else v
    }
    df_p <- tibble::tibble(
      id_orig       = vapply(valv_list, function(x) as.character(get_v(x, "id", "")), character(1)),
      codigo_orig   = vapply(valv_list, function(x) as.character(get_v(x, "codigo", "")), character(1)),
      Kg_Lunes      = vapply(valv_list, function(x) as.numeric(get_v(x, "Kg_Lunes", 0)), numeric(1)),
      Kg_Martes     = vapply(valv_list, function(x) as.numeric(get_v(x, "Kg_Martes", 0)), numeric(1)),
      Kg_Miercoles  = vapply(valv_list, function(x) as.numeric(get_v(x, "Kg_Miercoles", 0)), numeric(1)),
      Kg_Jueves     = vapply(valv_list, function(x) as.numeric(get_v(x, "Kg_Jueves", 0)), numeric(1)),
      Kg_Viernes    = vapply(valv_list, function(x) as.numeric(get_v(x, "Kg_Viernes", 0)), numeric(1)),
      Kg_Sabado     = vapply(valv_list, function(x) as.numeric(get_v(x, "Kg_Sabado", 0)), numeric(1)),
      Pct_Lunes     = vapply(valv_list, function(x) as.numeric(get_v(x, "Pct_Lunes", 0)), numeric(1)),
      Pct_Martes    = vapply(valv_list, function(x) as.numeric(get_v(x, "Pct_Martes", 0)), numeric(1)),
      Pct_Miercoles = vapply(valv_list, function(x) as.numeric(get_v(x, "Pct_Miercoles", 0)), numeric(1)),
      Pct_Jueves    = vapply(valv_list, function(x) as.numeric(get_v(x, "Pct_Jueves", 0)), numeric(1)),
      Pct_Viernes   = vapply(valv_list, function(x) as.numeric(get_v(x, "Pct_Viernes", 0)), numeric(1)),
      Pct_Sabado    = vapply(valv_list, function(x) as.numeric(get_v(x, "Pct_Sabado", 0)), numeric(1)),
      Kg_Total      = vapply(valv_list, function(x) as.numeric(get_v(x, "Kg_Total", 0)), numeric(1)),
      Pct_Total     = vapply(valv_list, function(x) as.numeric(get_v(x, "Pct_Total", 0)), numeric(1)),
      Ha_Cosechada  = vapply(valv_list, function(x) as.numeric(get_v(x, "Ha_Cosechada", 0)), numeric(1))
    ) %>%
      dplyr::mutate(
        codigo_kmz = normalizar_codigo_payload_a_kmz(codigo_orig),
        en_filtro  = if (is.null(ids_filt)) TRUE else (id_orig %in% ids_filt)
      ) %>%
      dplyr::group_by(codigo_kmz) %>%
      dplyr::summarise(
        en_filtro     = any(en_filtro),
        Kg_Lunes      = sum(Kg_Lunes, na.rm = TRUE),
        Kg_Martes     = sum(Kg_Martes, na.rm = TRUE),
        Kg_Miercoles  = sum(Kg_Miercoles, na.rm = TRUE),
        Kg_Jueves     = sum(Kg_Jueves, na.rm = TRUE),
        Kg_Viernes    = sum(Kg_Viernes, na.rm = TRUE),
        Kg_Sabado     = sum(Kg_Sabado, na.rm = TRUE),
        Pct_Lunes     = max(Pct_Lunes, na.rm = TRUE),
        Pct_Martes    = max(Pct_Martes, na.rm = TRUE),
        Pct_Miercoles = max(Pct_Miercoles, na.rm = TRUE),
        Pct_Jueves    = max(Pct_Jueves, na.rm = TRUE),
        Pct_Viernes   = max(Pct_Viernes, na.rm = TRUE),
        Pct_Sabado    = max(Pct_Sabado, na.rm = TRUE),
        Kg_Total      = sum(Kg_Total, na.rm = TRUE),
        Pct_Total     = pmin(100, max(Pct_Total, na.rm = TRUE)),
        Ha_Cosechada  = sum(Ha_Cosechada, na.rm = TRUE),
        .groups       = "drop"
      )

    dias_nom <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado")
    mat_kg  <- as.matrix(df_p[, c("Kg_Lunes", "Kg_Martes", "Kg_Miercoles", "Kg_Jueves", "Kg_Viernes", "Kg_Sabado")])
    mat_pct <- as.matrix(df_p[, c("Pct_Lunes", "Pct_Martes", "Pct_Miercoles", "Pct_Jueves", "Pct_Viernes", "Pct_Sabado")])

    df_p$Dia_Dom <- vapply(seq_len(nrow(df_p)), function(i) {
      if (any(mat_kg[i, ] > 0)) {
        dias_nom[which.max(mat_kg[i, ])]
      } else if (any(mat_pct[i, ] > 0)) {
        dias_nom[which.max(mat_pct[i, ])]
      } else {
        NA_character_
      }
    }, character(1))

    df_p$Detalle_Dias <- vapply(seq_len(nrow(df_p)), function(i) {
      act <- which(mat_kg[i, ] > 0 | mat_pct[i, ] > 0)
      if (length(act) == 0) return("Sin cosecha / programación")
      paste(vapply(act, function(k) {
        paste0(dias_nom[k], ": ", formatC(mat_kg[i, k], format = "f", digits = 0, big.mark = ","), " kg")
      }, character(1)), collapse = " · ")
    }, character(1))
  } else {
    df_p <- tibble::tibble(
      codigo_kmz = character(), en_filtro = logical(), Kg_Total = numeric(),
      Pct_Total = numeric(), Ha_Cosechada = numeric(), Dia_Dom = character(), Detalle_Dias = character()
    )
  }

  sf_m <- sf_base %>%
    dplyr::left_join(df_p, by = c("codigo_norm" = "codigo_kmz"))

  tiene_filtro_activo <- !is.null(ids_filt)
  en_f <- if (tiene_filtro_activo) dplyr::coalesce(sf_m$en_filtro, FALSE) else rep(TRUE, nrow(sf_m))
  dia_cols <- unname(COLORES_DIA_KMZ_ACP[sf_m$Dia_Dom])

  sf_m$fill_col <- ifelse(!sf_m$es_valvula | !en_f | is.na(dia_cols), "#CBD5E1", dia_cols)
  sf_m$fill_op  <- ifelse(!sf_m$es_valvula | !en_f | is.na(dia_cols), 0.16, 0.82)

  rend_v <- ifelse(!is.na(sf_m$Ha_Cosechada) & sf_m$Ha_Cosechada > 0 & !is.na(sf_m$Kg_Total),
                   sf_m$Kg_Total / sf_m$Ha_Cosechada, NA_real_)

  sf_m$lbl_html <- paste0(
    "<div style='font-family:Inter,sans-serif;font-size:12px;line-height:1.45;'>",
    "<strong>", sf_m$codigo_norm, "</strong> · ", sf_m$Variedad, "<br/>",
    "<span style='color:#64748B;'>", sf_m$Breeder, " · Área: ",
    ifelse(is.na(sf_m$Area_Ha), "—", formatC(sf_m$Area_Ha, format = "f", digits = 2)), " ha</span><br/>",
    "<b>Total:</b> ", formatC(dplyr::coalesce(sf_m$Kg_Total, 0), format = "f", digits = 0, big.mark = ","), " kg · ",
    "<b>Ha:</b> ", formatC(dplyr::coalesce(sf_m$Ha_Cosechada, 0), format = "f", digits = 2), " ha · ",
    "<b>Rend:</b> ", ifelse(is.na(rend_v), "—", paste0(formatC(rend_v, format = "f", digits = 0, big.mark = ","), " kg/ha")), "<br/>",
    "<span style='color:#0284C7;'>", dplyr::coalesce(sf_m$Detalle_Dias, "Sin actividad en semana"), "</span>",
    "</div>"
  )

  titulo_leg <- paste0(
    ifelse(modo_target == "ajustado", "Proyectado / Ajustado · S", "Cosecha Real · S"),
    payload_mapa$semana
  )

  m_leaf <- leaflet::leaflet(sf_m, options = leaflet::leafletOptions(preferCanvas = TRUE)) %>%
    leaflet::addProviderTiles(leaflet::providers$Esri.WorldImagery, group = "Satélite") %>%
    leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron, group = "Claro") %>%
    leaflet::addPolygons(
      layerId = ~codigo_norm,
      fillColor = ~fill_col,
      fillOpacity = ~fill_op,
      color = "#FFFFFF",
      weight = 0.75,
      label = ~lapply(lbl_html, htmltools::HTML),
      highlightOptions = leaflet::highlightOptions(weight = 2.2, color = "#0F172A", bringToFront = TRUE)
    ) %>%
    leaflet::addLayersControl(
      baseGroups = c("Satélite", "Claro"),
      options = leaflet::layersControlOptions(collapsed = TRUE)
    ) %>%
    leaflet::addLegend(
      "bottomright",
      colors = unname(COLORES_DIA_KMZ_ACP),
      labels = names(COLORES_DIA_KMZ_ACP),
      title = titulo_leg,
      opacity = 0.9
    )

  t1 <- proc.time()[["elapsed"]]
  attr(m_leaf, "kmz_build_ms") <- round((t1 - t0) * 1000, 1)
  m_leaf
}
