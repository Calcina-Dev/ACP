# ==============================================================================
# MOTOR GEOSPACIAL KMZ -> RDS + JSON COMPACTO (BENCHMARK DE CARGA)
# Lee el KMZ oficial más actual, cruza variedades y áreas desde valvulas_normalizadas.rds
# (Rutas de Cosecha), normaliza módulos desagregados (9.1, 9.2, 11.1, 11.2, 13.1, 13.2, 14.1, 14.2)
# y proyecta coordenadas para renderizado instantáneo en Canvas 2D y Leaflet preferCanvas.
# ==============================================================================

compilar_kmz_acp <- function(
    kmz_path = "d:/ACP/Mapa_Sector_Modulo_Turno_Valvula_corregido.kmz.zip",
    valvulas_rds_path = "d:/ACP/Rutas de Cosecha/valvulas_normalizadas.rds",
    out_rds = "d:/ACP/Dashboard General/data/kmz_compilado.rds",
    out_json = "d:/ACP/Dashboard General/www/kmz_geometria.json"
) {
  t0 <- proc.time()[["elapsed"]]
  dir.create(dirname(out_rds), recursive = TRUE, showWarnings = FALSE)
  dir.create(dirname(out_json), recursive = TRUE, showWarnings = FALSE)

  td <- tempfile("kmz_extract_")
  dir.create(td, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  utils::unzip(kmz_path, exdir = td, overwrite = TRUE)
  kml_file <- list.files(td, pattern = "\\.kml$", full.names = TRUE, recursive = TRUE)[1]
  if (is.na(kml_file) || !file.exists(kml_file)) {
    stop("No se encontró archivo .kml dentro de: ", kmz_path)
  }

  doc <- xml2::read_xml(kml_file)
  ns  <- xml2::xml_ns(doc)
  pms <- xml2::xml_find_all(doc, ".//d1:Placemark", ns)

  # Cargar catálogo de variedades / áreas desde Rutas de Cosecha
  valv_ref <- readRDS(valvulas_rds_path)
  valv_ref <- valv_ref %>%
    dplyr::mutate(
      codigo_clean = norm_codigo_valvula_acp(codigo),
      Variedad_Clean = limpiar_variedad_acp(Variedad),
      Area_Num = suppressWarnings(as.numeric(`Área`))
    ) %>%
    dplyr::group_by(codigo_clean) %>%
    dplyr::summarise(
      Variedad_Ref = paste(unique(Variedad_Clean[!is.na(Variedad_Clean) & Variedad_Clean != "SIN VARIEDAD"]), collapse = " / "),
      Area_Ref = sum(Area_Num, na.rm = TRUE),
      Grupo_Ref = dplyr::first(as.character(Grupo)),
      Sector_Ref = dplyr::first(as.character(Sector)),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      Variedad_Ref = ifelse(Variedad_Ref == "", NA_character_, Variedad_Ref),
      Area_Ref = ifelse(Area_Ref <= 0, NA_real_, Area_Ref)
    )

  # Parsear cada Placemark
  registros <- vector("list", length(pms))
  all_lons <- numeric(0)
  all_lats <- numeric(0)
  total_vertices <- 0L

  for (i in seq_along(pms)) {
    pm <- pms[[i]]
    nm_raw <- trimws(xml2::xml_text(xml2::xml_find_first(pm, "./d1:name", ns)))
    coord_node <- xml2::xml_find_first(pm, ".//d1:Polygon//d1:outerBoundaryIs//d1:LinearRing//d1:coordinates", ns)
    if (is.na(coord_node)) next

    coord_txt <- trimws(xml2::xml_text(coord_node))
    tokens <- strsplit(coord_txt, "\\s+")[[1]]
    tokens <- tokens[nzchar(tokens)]
    if (length(tokens) < 3) next

    mat <- do.call(rbind, lapply(tokens, function(tk) {
      parts <- suppressWarnings(as.numeric(strsplit(tk, ",")[[1]]))
      if (length(parts) >= 2 && all(is.finite(parts[1:2]))) parts[1:2] else c(NA_real_, NA_real_)
    }))
    mat <- mat[stats::complete.cases(mat), , drop = FALSE]
    if (nrow(mat) < 3) next

    total_vertices <- total_vertices + nrow(mat)
    all_lons <- c(all_lons, mat[, 1])
    all_lats <- c(all_lats, mat[, 2])

    # Extraer códigos (soporta combinados como "S9-M11-T24-V92 + S9-M11-T24-V102" y lotes "-L7" -> "-V7")
    partes_nm <- trimws(strsplit(nm_raw, "\\+")[[1]])
    partes_nm_v <- sub("([-_])L([0-9]+)$", "\\1V\\2", partes_nm, ignore.case = TRUE)
    codigos_cand <- unique(norm_codigo_valvula_acp(partes_nm_v))
    cod_principal <- codigos_cand[1]

    # Extraer Sector, Módulo, Turno, Válvula desde el nombre del KMZ (soporta -V# y -L#)
    m_match <- regmatches(nm_raw, regexec("S([0-9]+)-M([0-9]+(?:\\.[0-9]+)?)-T([0-9]+)-[VL]([0-9]+)", nm_raw))[[1]]
    es_valvula <- length(m_match) == 5
    if (es_valvula) {
      sec_raw <- m_match[2]
      mod_raw <- m_match[3]
      tur_raw <- m_match[4]
      val_raw <- m_match[5]
      mod_des <- normalizar_modulo_desagregado(mod_raw, tur_raw)
      codigo_des <- homologar_codigo_mapa_acp(paste0("M", mod_des, "-T", as.integer(tur_raw), "-V", as.integer(val_raw)))
      tur_raw <- extraer_turno_desde_codigo(codigo_des, as.character(as.integer(tur_raw)))
      codigos_cand <- unique(c(codigos_cand, codigo_des, sub("^M([0-9]+)\\.[0-9]+-", "M\\1-", codigo_des)))
    } else {
      sec_raw <- NA_character_
      mod_raw <- NA_character_
      tur_raw <- NA_character_
      val_raw <- NA_character_
      mod_des <- NA_character_
      codigo_des <- nm_raw
    }

    # Cruce con catálogo de variedades de Rutas de Cosecha
    ref_hits <- valv_ref[valv_ref$codigo_clean %in% codigos_cand, , drop = FALSE]
    if (nrow(ref_hits) > 0) {
      var_match <- paste(unique(na.omit(ref_hits$Variedad_Ref)), collapse = " / ")
      if (var_match == "") var_match <- NA_character_
      area_match <- sum(ref_hits$Area_Ref, na.rm = TRUE)
      if (!is.finite(area_match) || area_match <= 0) area_match <- NA_real_
      grupo_match <- ref_hits$Grupo_Ref[1]
    } else {
      var_match <- NA_character_
      area_match <- NA_real_
      grupo_match <- NA_character_
    }

    var_primaria <- if (!is.na(var_match)) trimws(strsplit(var_match, "/")[[1]][1]) else "SIN VARIEDAD"
    breeder_val  <- if (es_valvula) clasificar_breeder_acp(var_primaria, mod = mod_des) else "Infraestructura"
    prog_val     <- if (es_valvula) clasificar_programa_comercial(var_primaria, mod = mod_des) else "Infraestructura"
    zona_clima   <- if (es_valvula) asignar_zona_clima_acp(mod_des) else NA_character_

    registros[[i]] <- list(
      idx = i,
      nombre_kmz = nm_raw,
      codigo_raw = cod_principal,
      codigo_norm = codigo_des,
      codigos_todos = paste(codigos_cand, collapse = "|"),
      es_valvula = es_valvula,
      Sector = sec_raw,
      Modulo_Raw = mod_raw,
      Modulo = mod_des,
      Turno = if (!is.na(tur_raw)) as.character(as.integer(tur_raw)) else NA_character_,
      Valvula = if (!is.na(val_raw)) as.character(as.integer(val_raw)) else NA_character_,
      Variedad = var_primaria,
      Variedad_Full = ifelse(is.na(var_match), "SIN VARIEDAD", var_match),
      Breeder = breeder_val,
      Programa = prog_val,
      Zona_Clima = zona_clima,
      Area_Ha = area_match,
      Grupo = grupo_match,
      cx = mean(mat[, 1]),
      cy = mean(mat[, 2]),
      coords = mat
    )
  }

  registros <- Filter(Negate(is.null), registros)

  # Proyección rápida a plano 2D normalizado [0..1] con corrección coseno de latitud
  min_lon <- min(all_lons); max_lon <- max(all_lons)
  min_lat <- min(all_lats); max_lat <- max(all_lats)
  mean_lat_rad <- mean(c(min_lat, max_lat)) * pi / 180
  cos_lat <- cos(mean_lat_rad)

  span_x <- (max_lon - min_lon) * cos_lat
  span_y <- (max_lat - min_lat)
  max_span <- max(span_x, span_y)

  # Construir data.frame de atributos + lista de geometrías proyectadas
  meta_df <- dplyr::bind_rows(lapply(registros, function(r) {
    tibble::tibble(
      idx = r$idx,
      nombre_kmz = r$nombre_kmz,
      codigo_raw = r$codigo_raw,
      codigo_norm = r$codigo_norm,
      codigos_todos = r$codigos_todos,
      es_valvula = r$es_valvula,
      Sector = r$Sector,
      Modulo_Raw = r$Modulo_Raw,
      Modulo = r$Modulo,
      Turno = r$Turno,
      Valvula = r$Valvula,
      Variedad = r$Variedad,
      Variedad_Full = r$Variedad_Full,
      Breeder = r$Breeder,
      Programa = r$Programa,
      Zona_Clima = r$Zona_Clima,
      Area_Ha = r$Area_Ha,
      Grupo = r$Grupo,
      lon = r$cx,
      lat = r$cy
    )
  }))

  # Geometría ligera para Canvas 2D (coordenadas redondeadas a 4 decimales)
  geom_canvas <- lapply(registros, function(r) {
    px <- round(((r$coords[, 1] - min_lon) * cos_lat) / max_span, 5)
    py <- round(1 - ((r$coords[, 2] - min_lat) / max_span), 5)
    list(
      id = r$codigo_norm,
      raw = r$codigo_raw,
      kmz = r$nombre_kmz,
      v = r$es_valvula,
      mod = r$Modulo,
      tur = r$Turno,
      val = r$Valvula,
      var = r$Variedad,
      brd = r$Breeder,
      zn = r$Zona_Clima,
      ha = ifelse(is.na(r$Area_Ha), 0, round(r$Area_Ha, 2)),
      cx = round(((r$cx - min_lon) * cos_lat) / max_span, 5),
      cy = round(1 - ((r$cy - min_lat) / max_span), 5),
      pts = unname(lapply(seq_len(nrow(r$coords)), function(k) c(px[k], py[k])))
    )
  })

  # También guardar sf_obj ligero para Leaflet preferCanvas
  sfc_list <- lapply(registros, function(r) {
    m <- r$coords
    if (!all(m[1, ] == m[nrow(m), ])) m <- rbind(m, m[1, ])
    sf::st_polygon(list(m))
  })
  sf_obj <- sf::st_sf(meta_df, geometry = sf::st_sfc(sfc_list, crs = 4326))

  t1 <- proc.time()[["elapsed"]]
  benchmark <- list(
    fecha_compilacion = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    kmz_bytes = file.info(kmz_path)$size,
    kml_parse_ms = round((t1 - t0) * 1000, 1),
    total_poligonos = nrow(meta_df),
    valvulas_productivas = sum(meta_df$es_valvula, na.rm = TRUE),
    cruce_variedad_ok = sum(meta_df$es_valvula & meta_df$Variedad != "SIN VARIEDAD", na.rm = TRUE),
    total_vertices = total_vertices,
    bbox = list(min_lon = min_lon, max_lon = max_lon, min_lat = min_lat, max_lat = max_lat, aspect = round(span_x / span_y, 4))
  )

  out_obj <- list(
    meta = meta_df,
    sf = sf_obj,
    benchmark = benchmark
  )

  saveRDS(out_obj, out_rds, compress = "xz")
  jsonlite::write_json(
    list(benchmark = benchmark, polygons = geom_canvas),
    out_json,
    auto_unbox = TRUE,
    digits = 5
  )

  out_obj$benchmark$rds_bytes <- file.info(out_rds)$size
  out_obj$benchmark$json_bytes <- file.info(out_json)$size
  saveRDS(out_obj, out_rds, compress = "xz")

  out_obj
}
