# ==============================================================================
# EXPORTADOR DE BUNDLE UNIFICADO PARA DASHBOARD RUST (JSON COMPRIMIDO .json.gz)
# Reutiliza exactamente cargar_datos_dashboard() de Dashboard General para
# garantizar paridad 100% en normalización de módulos (9.1-14.2), cruces KMZ,
# conciliación SAP x Ruta, frecuencias y evaluaciones de conteo.
# ==============================================================================

resolver_raiz_arandano <- function() {
  subruta <- file.path("Proyecciones Agrícolas ACP - General", "3.- Arándano")
  candidatos <- character(0)
  env_custom <- Sys.getenv("ACP_ARANDANO_ROOT", unset = "")
  if (nzchar(env_custom)) candidatos <- c(candidatos, env_custom)
  for (v in c("OneDriveCommercial", "OneDrive")) {
    od <- Sys.getenv(v, unset = "")
    if (nzchar(od)) candidatos <- c(candidatos, file.path(od, subruta))
  }
  up <- Sys.getenv("USERPROFILE", unset = "")
  if (nzchar(up)) {
    candidatos <- c(
      candidatos,
      file.path(up, "OneDrive - AGRICOLA CERRO PRIETO S.A", subruta),
      file.path(up, "AGRICOLA CERRO PRIETO S.A", subruta)
    )
    od_dirs <- tryCatch(list.dirs(up, full.names = TRUE, recursive = FALSE), error = function(e) character(0))
    od_dirs <- od_dirs[grepl("OneDrive", basename(od_dirs), ignore.case = TRUE)]
    if (length(od_dirs) > 0) candidatos <- c(candidatos, file.path(od_dirs, subruta))
  }
  candidatos <- unique(gsub("\\\\", "/", candidatos[nzchar(candidatos)]))
  for (p in candidatos) {
    if (dir.exists(p)) return(p)
  }
  if (length(candidatos) > 0) candidatos[1] else file.path(path.expand("~"), "OneDrive - AGRICOLA CERRO PRIETO S.A", subruta)
}

exportar_bundle_dashboard_rust <- function(
    base_dir   = "d:/ACP",
    app_r_dir  = "d:/ACP/Dashboard General",
    out_rust   = "d:/ACP/Dashboard Rust/data/MASTER_dashboard_rust.json.gz",
    out_local  = "d:/ACP/Actualizacion data maestra/MASTER_dashboard_rust.json.gz",
    out_drive  = file.path(resolver_raiz_arandano(), "Proyectos R", "MASTER_dashboard_rust.json.gz")
) {
  t0 <- proc.time()[["elapsed"]]
  suppressPackageStartupMessages({
    library(dplyr)
    library(tidyr)
    library(jsonlite)
  })

  env_loader <- new.env(parent = globalenv())
  source(file.path(app_r_dir, "R", "utils_normalizacion.R"), local = env_loader, encoding = "UTF-8")
  source(file.path(app_r_dir, "R", "kmz_engine.R"),          local = env_loader, encoding = "UTF-8")
  source(file.path(app_r_dir, "R", "data_loader.R"),         local = env_loader, encoding = "UTF-8")

  cat("🔄 [RUST BUNDLE] Cargando datos maestros con cargar_datos_dashboard()...\n")
  db <- env_loader$cargar_datos_dashboard(base_dir = base_dir, app_dir = app_r_dir)

  # Precalcular macro-polígonos disueltos para "Agrupar por Dimensiones" (sin requerir GEOS en Rust/móvil)
  group_geoms <- list()
  tryCatch({
    gj_path <- file.path(app_r_dir, "www", "kmz_wgs84.geojson")
    if (file.exists(gj_path) && requireNamespace("sf", quietly = TRUE)) {
      sf::sf_use_s2(FALSE)
      g_base <- sf::st_read(gj_path, quiet = TRUE)
      sf::st_crs(g_base) <- NA
      g_planar <- g_base %>%
        dplyr::select(idx) %>%
        dplyr::inner_join(
          db$kmz$meta %>%
            dplyr::filter(es_valvula) %>%
            dplyr::select(idx, codigo_norm, Programa, Breeder, Modulo, Turno, Variedad),
          by = "idx"
        )

      etiqueta_prog <- function(x) {
        x_chr <- as.character(x)
        ifelse(
          grepl("vivero|test block", x_chr, ignore.case = TRUE),
          "Test Block / Vivero",
          trimws(sub("^Kg\\s+", "", x_chr, ignore.case = TRUE))
        )
      }
      fmt_grp_lbl <- function(df, cols_g) {
        partes <- lapply(cols_g, function(col) {
          v <- as.character(df[[col]])
          if (col == "Programa") etiqueta_prog(v)
          else if (col == "Modulo") paste0("M", v)
          else if (col == "Turno") paste0("T", v)
          else v
        })
        do.call(paste, c(partes, list(sep = " · ")))
      }

      combos <- list(
        c("Programa"),
        c("Breeder"),
        c("Modulo"),
        c("Variedad"),
        c("Modulo", "Turno"),
        c("Modulo", "Variedad"),
        c("Programa", "Modulo"),
        c("Programa", "Modulo", "Turno"),
        c("Programa", "Variedad"),
        c("Breeder", "Modulo"),
        c("Breeder", "Modulo", "Turno")
      )

      for (cols_ok in combos) {
        ckey <- paste(cols_ok, collapse = "|")
        g_in <- g_planar
        g_in$.grp_key <- do.call(paste, c(lapply(cols_ok, function(c) as.character(g_in[[c]])), list(sep = "||")))
        g_in$.grp_lbl <- fmt_grp_lbl(g_in, cols_ok)

        u <- g_in %>%
          dplyr::group_by(.grp_key, .grp_lbl) %>%
          dplyr::summarise(geometry = sf::st_union(sf::st_buffer(geometry, 0.00024)), .groups = "drop") %>%
          dplyr::mutate(geometry = sf::st_buffer(geometry, -0.00017)) %>%
          dplyr::filter(!sf::st_is_empty(geometry))

        u_parts <- suppressWarnings(sf::st_cast(sf::st_cast(u, "MULTIPOLYGON"), "POLYGON"))
        u_parts$.area_part <- as.numeric(sf::st_area(u_parts))
        u_parts <- u_parts %>%
          dplyr::group_by(.grp_key) %>%
          dplyr::mutate(.max_part = max(.area_part, na.rm = TRUE)) %>%
          dplyr::ungroup()

        poly_features <- lapply(seq_len(nrow(u_parts)), function(i) {
          coords_m <- sf::st_coordinates(u_parts$geometry[i])
          if (nrow(coords_m) < 4) return(NULL)
          ring <- lapply(seq_len(nrow(coords_m)), function(r) c(round(coords_m[r, 1], 5), round(coords_m[r, 2], 5)))
          list(
            type = "Feature",
            properties = list(grp_key = u_parts$.grp_key[i], grp_lbl = u_parts$.grp_lbl[i]),
            geometry = list(type = "Polygon", coordinates = list(ring))
          )
        })
        poly_features <- Filter(Negate(is.null), poly_features)

        lbl_parts <- u_parts %>% dplyr::filter(.area_part >= 0.15 * .max_part)
        pts <- suppressWarnings(sf::st_coordinates(sf::st_point_on_surface(lbl_parts$geometry)))
        labels_tbl <- data.frame(
          grp_key = lbl_parts$.grp_key,
          grp_lbl = lbl_parts$.grp_lbl,
          lng = round(pts[, 1], 5),
          lat = round(pts[, 2], 5),
          stringsAsFactors = FALSE
        )
        group_geoms[[ckey]] <- list(poly_features = poly_features, labels = labels_tbl)
      }
      cat(sprintf("   ✔ Macro-polígonos precalculados: %d combinaciones\n", length(group_geoms)))
    }
  }, error = function(e) {
    cat(sprintf("   ⚠️ No se pudieron precalcular macro-polígonos: %s\n", e$message))
  })

  # Preparar metadata ligera (sin listas gigantes de auditoría innecesarias para el arranque)
  meta_limpia <- list(
    fecha_actualizacion = if (!is.null(db$metadata$Fecha_Hora_Actualizacion_Str)) {
      as.character(db$metadata$Fecha_Hora_Actualizacion_Str)
    } else {
      format(Sys.time(), "%d/%m/%Y %H:%M:%S")
    },
    zona_horaria = "America/Lima",
    semanas_2026 = as.integer(db$semanas_2026),
    semana_actual = as.integer(db$semana_actual),
    generado_utc = format(Sys.time(), tz = "UTC", "%Y-%m-%dT%H:%M:%SZ"),
    schema_version = 1L
  )

  # Convertir fechas/timestamps a texto ISO para deserialización limpia en Rust
  limpiar_df <- function(df) {
    if (is.null(df) || !is.data.frame(df)) return(data.frame())
    df <- as.data.frame(df, stringsAsFactors = FALSE)
    for (col in names(df)) {
      if (inherits(df[[col]], "POSIXt")) {
        df[[col]] <- format(df[[col]], "%Y-%m-%dT%H:%M:%S")
      } else if (inherits(df[[col]], "Date")) {
        df[[col]] <- format(df[[col]], "%Y-%m-%d")
      } else if (is.factor(df[[col]])) {
        df[[col]] <- as.character(df[[col]])
      }
    }
    df
  }

  # Cargar registro de errores auditados de Conteo Rust (si existe) para indicadores de calidad de personal
  eval_errores_df <- data.frame()
  tryCatch({
    cand_err <- c(
      file.path(base_dir, "Conteo Rust", "data", "registro_errores_produccion.json.gz"),
      file.path(resolver_raiz_arandano(), "Proyectos R", "estado_apps", "registro_errores_produccion.json.gz"),
      "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Proyectos R/estado_apps/registro_errores_produccion.json.gz"
    )
    cand_ok <- cand_err[file.exists(cand_err)]
    if (length(cand_ok) > 0) {
      # Tomar el más reciente
      mt <- file.info(cand_ok)$mtime
      p_err <- cand_ok[which.max(mt)]
      con_e <- gzfile(p_err, open = "rb")
      txt_e <- paste(readLines(con_e, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      close(con_e)
      df_e <- jsonlite::fromJSON(txt_e)
      if (is.data.frame(df_e) && nrow(df_e) > 0) {
        eval_errores_df <- limpiar_df(df_e)
        cat(sprintf("   ✔ Registro de errores Conteo cargado: %d registros (%s)\n", nrow(eval_errores_df), basename(p_err)))
      }
    }
  }, error = function(e) {
    cat(sprintf("   ⚠️ No se pudo leer registro_errores_produccion.json.gz: %s\n", e$message))
  })

  bundle <- list(
    meta = meta_limpia,
    kmz_benchmark = db$kmz$benchmark,
    kmz_meta = limpiar_df(db$kmz$meta),
    catalogo = limpiar_df(db$catalogo),
    cosecha = limpiar_df(db$cosecha),
    proyecciones = limpiar_df(db$proyecciones),
    ajustes_resumen = limpiar_df(db$ajustes_resumen),
    ajustes_ediciones = limpiar_df(db$ajustes_ediciones),
    ajustes_valvula = limpiar_df(db$ajustes_valvula),
    conteo = limpiar_df(db$conteo),
    maduracion_dias = limpiar_df(db$maduracion_dias),
    maduracion_turno_cal = limpiar_df(db$maduracion_turno_cal),
    maduracion_mv_cal = limpiar_df(db$maduracion_mv_cal),
    curvas_maduracion = limpiar_df(db$curvas_maduracion),
    clima = limpiar_df(db$clima),
    conciliacion = limpiar_df(db$conciliacion),
    ruta_pasadas = limpiar_df(db$ruta_pasadas),
    frecuencia = limpiar_df(db$frecuencia),
    frecuencia_obj = limpiar_df(db$frecuencia_obj),
    eval_conteo = limpiar_df(db$eval_conteo),
    prog_conteo = limpiar_df(db$prog_conteo),
    eval_errores = eval_errores_df,
    group_geoms = group_geoms
  )

  dir.create(dirname(out_rust), recursive = TRUE, showWarnings = FALSE)
  con <- gzfile(out_rust, open = "wb", compression = 6)
  on.exit(tryCatch(close(con), error = function(e) NULL), add = TRUE)
  json_txt <- jsonlite::toJSON(bundle, auto_unbox = TRUE, na = "null", digits = 6)
  writeChar(json_txt, con, eos = NULL, useBytes = TRUE)
  close(con)

  size_mb <- file.size(out_rust) / (1024 * 1024)
  dt <- round(proc.time()[["elapsed"]] - t0, 2)
  cat(sprintf("   ✔ Bundle Rust generado: %s (%.2f MB en %.2fs)\n", out_rust, size_mb, dt))

  # Espejo local en Actualizacion data maestra
  if (!is.null(out_local) && nzchar(out_local)) {
    tryCatch({
      dir.create(dirname(out_local), recursive = TRUE, showWarnings = FALSE)
      file.copy(out_rust, out_local, overwrite = TRUE)
      cat(sprintf("   ✔ Espejo local actualizado: %s\n", out_local))
    }, error = function(e) {
      cat(sprintf("   ⚠️ No se pudo copiar espejo local: %s\n", e$message))
    })
  }

  # Espejo en Google Drive (G:) para tablets/celulares
  if (!is.null(out_drive) && nzchar(out_drive) && dir.exists(dirname(out_drive))) {
    tryCatch({
      file.copy(out_rust, out_drive, overwrite = TRUE)
      cat(sprintf("   ✔ Bundle Rust copiado a Google Drive: %s\n", out_drive))
    }, error = function(e) {
      cat(sprintf("   ⚠️ No se pudo copiar a Google Drive: %s\n", e$message))
    })
  }

  invisible(out_rust)
}

# Ejecutar automáticamente si se invoca directamente con Rscript
if (sys.nframe() == 0) {
  exportar_bundle_dashboard_rust()
}
