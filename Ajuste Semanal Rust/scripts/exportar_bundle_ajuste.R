# ==============================================================================
# EXPORTADOR DE BUNDLE PARA AJUSTE SEMANAL RUST (JSON COMPRIMIDO .json.gz)
# Fuentes (mismo orden de prioridad que Actualizacion Semanal/app.R):
#   1. G:/.../Proyectos R/MASTER_datos_arandano_2026.RData (data maestra viva)
#   2. D:/ACP/Actualizacion data maestra/MASTER_datos_arandano_2026.RData
#   3. D:/ACP/Actualizacion Semanal/datos_maestros_cosecha_2026.RData
# Estado de apps (ediciones, válvulas, escenarios, rutas): G:/.../estado_apps/*.rds
# (se toma el archivo más reciente entre Drive y la copia local).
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

exportar_bundle_ajuste_rust <- function(
    base_dir   = "D:/ACP",
    origen_dir = "D:/ACP/Actualizacion Semanal",
    drive_dir  = file.path(resolver_raiz_arandano(), "Proyectos R"),
    out_file   = "D:/ACP/Ajuste Semanal Rust/data/MASTER_ajuste_semanal.json.gz",
    out_local  = "D:/ACP/Actualizacion data maestra/MASTER_ajuste_semanal.json.gz",
    out_drive  = file.path(resolver_raiz_arandano(), "Proyectos R", "MASTER_ajuste_semanal.json.gz")
) {
  t0 <- proc.time()[["elapsed"]]
  suppressPackageStartupMessages({
    library(dplyr)
    library(jsonlite)
  })
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)

  # ---------------------------------------------------------------------------
  # 1. Data maestra (.RData): elegir la fuente existente MÁS RECIENTE
  # ---------------------------------------------------------------------------
  cand_rdata <- c(
    file.path(drive_dir, "MASTER_datos_arandano_2026.RData"),
    file.path(base_dir, "Actualizacion data maestra", "MASTER_datos_arandano_2026.RData"),
    file.path(origen_dir, "datos_maestros_cosecha_2026.RData")
  )
  cand_rdata <- cand_rdata[file.exists(cand_rdata)]
  if (length(cand_rdata) == 0) stop("No se encontró ninguna data maestra .RData")
  rdata_path <- cand_rdata[which.max(file.info(cand_rdata)$mtime)]
  env <- new.env()
  load(rdata_path, envir = env)
  cat("Data maestra:", rdata_path, "(", as.character(file.info(rdata_path)$mtime), ")\n")

  estado_dir <- file.path(drive_dir, "estado_apps")
  # Lee el .rds más reciente entre Drive (estado_apps) y local (Actualizacion Semanal)
  leer_estado <- function(nombre_drive, nombre_local, default = NULL) {
    cands <- c(file.path(estado_dir, nombre_drive), file.path(origen_dir, nombre_local))
    cands <- cands[file.exists(cands)]
    if (length(cands) == 0) return(default)
    p <- cands[which.max(file.info(cands)$mtime)]
    tryCatch(readRDS(p), error = function(e) default)
  }

  limpiar_df <- function(df) {
    if (is.null(df) || !is.data.frame(df)) return(data.frame())
    df <- as.data.frame(df)
    for (nm in names(df)) {
      if (inherits(df[[nm]], "Date") || inherits(df[[nm]], "POSIXt")) {
        df[[nm]] <- as.character(df[[nm]])
      } else if (is.factor(df[[nm]])) {
        df[[nm]] <- as.character(df[[nm]])
      } else if (is.list(df[[nm]])) {
        df[[nm]] <- NULL
      }
    }
    df
  }
  sin_tildes_cols <- function(df) {
    if (is.null(df) || !is.data.frame(df) || ncol(df) == 0) return(df)
    names(df) <- chartr("áéíóúÁÉÍÓÚñÑ", "aeiouAEIOUnN", names(df))
    df
  }
  num0 <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }

  # ---------------------------------------------------------------------------
  # 2. Cosecha SAP agregada por día/válvula
  # ---------------------------------------------------------------------------
  dias_es <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
  df_cos_clean <- env$df_cosecha %>%
    mutate(
      Fecha_dt     = as.Date(Fecha),
      Wday_Idx     = as.integer(format(Fecha_dt, "%u")),
      Dia_Sem      = ifelse(!is.na(Wday_Idx) & Wday_Idx >= 1 & Wday_Idx <= 7, dias_es[Wday_Idx], "Lunes"),
      Campana      = as.character(`Campaña`),
      Semana       = suppressWarnings(as.integer(Semana)),
      Sector       = trimws(as.character(Sector)),
      Modulo       = trimws(as.character(`Módulo`)),
      Turno        = trimws(as.character(Turno)),
      Valvula      = trimws(as.character(`Válvula`)),
      Variedad     = toupper(trimws(as.character(Variedad))),
      Tipo_Cosecha = coalesce(as.character(Tipo_Cosecha), ""),
      Es_Testblock = coalesce(as.logical(Es_Testblock), FALSE) | toupper(as.character(Es_Testblock)) %in% c("SI", "TRUE"),
      Kg_Total     = num0(`Kg Total`),
      Area         = num0(`Área`)
    ) %>%
    filter(!is.na(Semana)) %>%
    group_by(Campana, Semana, Dia_Sem, Wday_Idx, Sector, Modulo, Turno, Valvula, Variedad, Tipo_Cosecha, Es_Testblock) %>%
    summarise(
      Kg_Total = round(sum(Kg_Total, na.rm = TRUE), 2),
      Area     = round(max(Area, na.rm = TRUE), 4),
      Fecha    = as.character(min(Fecha_dt, na.rm = TRUE)),
      .groups  = "drop"
    )

  # ---------------------------------------------------------------------------
  # 3. Proyecciones / Válvulas / Tratamientos
  # ---------------------------------------------------------------------------
  df_proy <- env$df_proyecciones %>%
    transmute(
      Campana    = as.character(`Campaña`),
      Semana     = suppressWarnings(as.integer(Semana)),
      Version    = coalesce(as.character(Version), ""),
      Sector     = trimws(as.character(coalesce(as.character(Sector_join), as.character(Sector)))),
      Modulo     = trimws(as.character(coalesce(as.character(`Módulo_join`), as.character(`Módulo`)))),
      Turno      = trimws(as.character(coalesce(as.character(Turno_join), as.character(Turno)))),
      Variedad   = toupper(trimws(as.character(coalesce(as.character(Variedad_join), as.character(Variedad))))),
      Proyeccion = round(num0(`Proyección`), 2)
    ) %>%
    filter(!is.na(Semana))

  df_valv <- env$df_valvulas %>%
    transmute(
      id          = as.character(id),
      codigo      = as.character(codigo),
      codigo_norm = as.character(codigo_norm),
      Sector      = trimws(as.character(Sector)),
      Modulo      = trimws(as.character(`Módulo`)),
      Turno       = trimws(as.character(Turno)),
      Valvula     = trimws(as.character(`Válvula`)),
      Variedad    = toupper(trimws(as.character(Variedad))),
      Grupo       = coalesce(as.character(Grupo), ""),
      Area        = round(num0(`Área`), 4)
    )

  df_trat <- if (!is.null(env$df_tratamientos)) {
    env$df_tratamientos %>%
      transmute(Campana = as.character(Campania), Modulo = trimws(as.character(Modulo)),
                Tratamiento = as.character(Tratamiento))
  } else data.frame()

  # ---------------------------------------------------------------------------
  # 4. Histórico oficial SAP por válvula (df_hist_oficial_wide): base de la
  #    conciliación Campo vs SAP, Ha reales y frecuencias (igual que app.R)
  # ---------------------------------------------------------------------------
  hw <- env$df_hist_oficial_wide
  df_hist <- if (!is.null(hw) && nrow(hw) > 0) {
    g <- function(c) if (c %in% names(hw)) num0(hw[[c]]) else rep(0, nrow(hw))
    data.frame(
      Campana     = as.character(hw$`Campaña`),
      Semana      = suppressWarnings(as.integer(hw$Semana)),
      Pasada      = suppressWarnings(as.integer(coalesce(as.numeric(hw$Pasada), 1))),
      Sector      = trimws(as.character(hw$Sector)),
      Modulo      = trimws(as.character(hw$`Módulo_Norm`)),
      Turno       = trimws(as.character(hw$Turno_Norm)),
      Codigo_Valv = as.character(hw$Codigo_Valv),
      Variedad    = toupper(trimws(as.character(hw$Variedad))),
      Area_Ha     = round(g("Area_Ha"), 4),
      Kg_Lunes = g("Kg_Lunes"), Kg_Martes = g("Kg_Martes"), Kg_Miercoles = g("Kg_Miércoles"),
      Kg_Jueves = g("Kg_Jueves"), Kg_Viernes = g("Kg_Viernes"), Kg_Sabado = g("Kg_Sábado"),
      Ha_Lunes = g("Ha_Lunes"), Ha_Martes = g("Ha_Martes"), Ha_Miercoles = g("Ha_Miércoles"),
      Ha_Jueves = g("Ha_Jueves"), Ha_Viernes = g("Ha_Viernes"), Ha_Sabado = g("Ha_Sábado"),
      Kg_Total_Sem = g("Kg_Total_Sem"), Ha_Total_Sem = g("Ha_Total_Sem"),
      stringsAsFactors = FALSE
    ) %>% filter(!is.na(Semana))
  } else data.frame()

  # ---------------------------------------------------------------------------
  # 5. Rutas de cosecha (mapa): RUTAS_mapa_cosecha.rds de estado_apps (vivo)
  # ---------------------------------------------------------------------------
  rutas_src <- leer_estado("RUTAS_mapa_cosecha.rds", "rutas_cosecha_mapa.rds", NULL)
  if (is.null(rutas_src) || nrow(rutas_src) == 0) {
    rutas_src <- tryCatch(readRDS(file.path(base_dir, "Rutas de Cosecha", "rutas_cosecha_mapa.rds")), error = function(e) env$estado_rutas_cosecha)
  }
  df_rutas <- if (!is.null(rutas_src) && nrow(rutas_src) > 0) {
    r <- rutas_src
    gr <- function(c) if (c %in% names(r)) num0(r[[c]]) else rep(0, nrow(r))
    gs <- function(c) if (c %in% names(r)) as.character(r[[c]]) else rep("", nrow(r))
    data.frame(
      Campana       = as.character(r$`Campaña`),
      Semana        = suppressWarnings(as.integer(r$Semana)),
      Tipo_Registro = coalesce(gs("Tipo_Registro"), ""),
      id            = gs("id"),
      codigo        = gs("codigo"),
      codigo_norm   = coalesce(gs("codigo_norm"), gs("Codigo_Valvula")),
      Sector        = trimws(gs("Sector")),
      Modulo        = trimws(gs("Módulo")),
      Turno         = trimws(gs("Turno")),
      Variedad      = toupper(trimws(gs("Variedad"))),
      Area          = round(gr("Área"), 4),
      Num_Pasada    = as.integer(ifelse(gr("Num_Pasada") > 0, gr("Num_Pasada"), 1)),
      Ha_Lunes = gr("Ha_Lunes"), Ha_Martes = gr("Ha_Martes"), Ha_Miercoles = gr("Ha_Miércoles"),
      Ha_Jueves = gr("Ha_Jueves"), Ha_Viernes = gr("Ha_Viernes"), Ha_Sabado = gr("Ha_Sábado"),
      Ha_Total_Prog = gr("Ha_Total_Prog"),
      Kg_Lunes = gr("Kg_Lunes"), Kg_Martes = gr("Kg_Martes"), Kg_Miercoles = gr("Kg_Miércoles"),
      Kg_Jueves = gr("Kg_Jueves"), Kg_Viernes = gr("Kg_Viernes"), Kg_Sabado = gr("Kg_Sábado"),
      Kg_Total_Prog = gr("Kg_Total_Prog"),
      cells_str     = coalesce(gs("cells_str"), ""),
      stringsAsFactors = FALSE
    ) %>% filter(!is.na(Semana))
  } else data.frame()

  # ---------------------------------------------------------------------------
  # 6. Conteos, curvas de maduración, homologados, clima
  # ---------------------------------------------------------------------------
  conteo_src <- env$df_conteo_historico
  df_conteo_sum <- if (!is.null(conteo_src) && nrow(conteo_src) > 0) {
    conteo_src %>%
      filter(toupper(trimws(coalesce(as.character(Fundo), "ACP"))) == "ACP") %>%
      mutate(
        Campana  = as.character(`Campaña`),
        Semana   = suppressWarnings(as.integer(Semana)),
        Modulo   = trimws(as.character(`Módulo`)),
        Turno    = trimws(as.character(Turno)),
        Variedad = toupper(trimws(as.character(Variedad)))
      ) %>%
      filter(!is.na(Semana)) %>%
      group_by(Campana, Semana, Modulo, Turno, Variedad) %>%
      summarise(
        Boton = round(sum(Boton, na.rm = TRUE), 2), Flor = round(sum(Flor, na.rm = TRUE), 2),
        Pequena = round(sum(`Pequeña`, na.rm = TRUE), 2), Verde = round(sum(Verde, na.rm = TRUE), 2),
        Fase1 = round(sum(`Fase 1`, na.rm = TRUE), 2), Fase2 = round(sum(`Fase 2`, na.rm = TRUE), 2),
        Crema = round(sum(Crema, na.rm = TRUE), 2), Madura = round(sum(Madura, na.rm = TRUE), 2),
        MuestraF = round(sum(MuestraF, na.rm = TRUE), 2), MuestraC = round(sum(MuestraC, na.rm = TRUE), 2),
        Carga_Floral = round(ifelse(sum(MuestraF, na.rm = TRUE) > 0,
                                    (sum(Boton, na.rm = TRUE) + sum(Flor, na.rm = TRUE)) / sum(MuestraF, na.rm = TRUE),
                                    mean(Total_Floral_Planta, na.rm = TRUE)), 3),
        .groups = "drop"
      )
  } else data.frame()

  df_fruta <- if (!is.null(env$df_conteo_fruta_semanal) && nrow(env$df_conteo_fruta_semanal) > 0) {
    env$df_conteo_fruta_semanal %>%
      transmute(
        Campana = as.character(`Campaña`), Semana = suppressWarnings(as.integer(Semana)),
        Version = coalesce(as.character(Version), ""), Sector = trimws(as.character(Sector)),
        Modulo = trimws(as.character(`Módulo`)), Turno = trimws(as.character(Turno)),
        Variedad = toupper(trimws(as.character(Variedad))),
        Sem_Conteo = suppressWarnings(as.integer(Sem_Conteo)),
        Verdes_Pl = round(num0(Verdes_Pl), 2), Fase1_Pl = round(num0(Fase1_Pl), 2),
        Fase2_Pl = round(num0(Fase2_Pl), 2), Cremas_Pl = round(num0(Cremas_Pl), 2),
        Maduras_Pl = round(num0(Maduras_Pl), 2),
        Kg_Sem1 = round(num0(Kg_Sem1), 2), Kg_Sem2 = round(num0(Kg_Sem2), 2), Kg_Sem3 = round(num0(Kg_Sem3), 2)
      ) %>% filter(!is.na(Semana))
  } else data.frame()

  df_curvas <- if (!is.null(env$df_curvas_maduracion) && nrow(env$df_curvas_maduracion) > 0) {
    env$df_curvas_maduracion %>%
      transmute(Campaign = suppressWarnings(as.integer(Campaign)), module = as.character(module),
                variant = as.character(variant), trial_start_week = suppressWarnings(as.integer(trial_start_week)),
                state = toupper(trimws(as.character(state))), sojourn_days = round(num0(sojourn_days), 2))
  } else data.frame()

  df_homol <- limpiar_df(env$df_sap_homologados)
  df_clima <- limpiar_df(env$df_clima_semanal)

  # ---------------------------------------------------------------------------
  # 7. Estado de apps (más reciente entre Drive y local)
  # ---------------------------------------------------------------------------
  ediciones_df <- leer_estado("AJUSTE_ediciones_manuales.rds", "ediciones_manuales_cosecha.rds", data.frame())
  ediciones_df <- sin_tildes_cols(limpiar_df(ediciones_df))

  ajuste_valv_df <- leer_estado("AJUSTE_valvulas_semana.rds", "ajuste_valvulas_semana.rds", env$estado_ajuste_valvulas)
  ajuste_valv_df <- sin_tildes_cols(limpiar_df(ajuste_valv_df))

  esc_raw <- leer_estado("AJUSTE_escenarios_semanales.rds", "escenarios_ajuste_semanal.rds", env$estado_escenarios_ajuste)
  escenarios_list <- list()
  if (!is.null(esc_raw) && nrow(esc_raw) > 0) {
    for (i in seq_len(nrow(esc_raw))) {
      r <- esc_raw[i, ]
      sub_df <- function(col) {
        if (col %in% names(r) && is.list(r[[col]]) && length(r[[col]]) > 0 && is.data.frame(r[[col]][[1]])) {
          sin_tildes_cols(limpiar_df(r[[col]][[1]]))
        } else data.frame()
      }
      escenarios_list[[i]] <- list(
        id_escenario         = as.character(r$Id_Escenario),
        nombre               = as.character(r$Nombre),
        descripcion          = coalesce(as.character(r$Descripcion), ""),
        campana              = as.character(r$`Campaña`),
        semana               = suppressWarnings(as.integer(r$Semana)),
        dia_desde            = coalesce(as.character(r$Dia_Desde), "Miércoles"),
        dia_hasta            = coalesce(as.character(r$Dia_Hasta), "Sábado"),
        total_kg_ajustados   = round(num0(r$Total_Kg_Ajustados), 2),
        total_kg_real_prev   = round(num0(r$Total_Kg_Real_Prev), 2),
        cosecha_ajustada_tot = round(num0(r$Cosecha_Ajustada_Tot), 2),
        num_turnos           = coalesce(as.integer(r$Num_Turnos), 0L),
        fecha_creacion       = as.character(r$Fecha_Creacion),
        fecha_modificacion   = as.character(r$Fecha_Modificacion),
        ediciones            = sub_df("Ediciones_Data"),
        valvulas             = sub_df("Valvulas_Data")
      )
    }
  }

  frec_mv   <- sin_tildes_cols(limpiar_df(leer_estado("AJUSTE_frecuencias_modulo_variedad.rds", "frecuencias_modulo_variedad_cosecha.rds", env$estado_frecuencias_obj)))
  mad_mv    <- sin_tildes_cols(limpiar_df(leer_estado("AJUSTE_dias_maduracion_modulo_variedad.rds", "dias_maduracion_modulo_variedad.rds", data.frame())))
  mad_turno <- sin_tildes_cols(limpiar_df(leer_estado("AJUSTE_dias_maduracion_turno.rds", "dias_maduracion_turno.rds", data.frame())))
  pct_rocio <- sin_tildes_cols(limpiar_df(leer_estado("AJUSTE_porcentajes_rocio_modulo.rds", "porcentajes_rocio_modulo.rds", data.frame())))

  modo_frec   <- as.character(leer_estado("AJUSTE_modo_frecuencia.rds", "modo_frecuencia_cosecha.rds", "automatico"))[1]
  sens_floral <- as.numeric(leer_estado("AJUSTE_sensibilidad_floral.rds", "sensibilidad_maduracion_floral.rds", 100))[1]
  umbral_av   <- as.numeric(leer_estado("AJUSTE_umbral_avance_s1.rds", "umbral_avance_s1.rds", 15))[1]
  elast_frec  <- as.numeric(leer_estado("AJUSTE_elasticidad_frecuencia.rds", "elasticidad_frecuencia_cosecha.rds", 70))[1]

  bundle <- list(
    meta = list(
      generado_en     = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      fuente_rdata    = rdata_path,
      fecha_rdata     = format(file.info(rdata_path)$mtime, "%Y-%m-%d %H:%M:%S"),
      n_cosecha       = nrow(df_cos_clean),
      n_proyecciones  = nrow(df_proy),
      n_valvulas      = nrow(df_valv),
      n_rutas         = nrow(df_rutas),
      n_hist_oficial  = nrow(df_hist),
      n_conteo_floral = nrow(df_conteo_sum),
      n_conteo_fruta  = nrow(df_fruta)
    ),
    cosecha        = df_cos_clean,
    proyecciones   = df_proy,
    valvulas       = df_valv,
    rutas          = df_rutas,
    hist_oficial   = df_hist,
    tratamientos   = df_trat,
    curvas_maduracion = df_curvas,
    conteo_floral  = df_conteo_sum,
    conteo_fruta   = df_fruta,
    homologados    = df_homol,
    clima          = df_clima,
    state_inicial  = list(
      ediciones_manuales  = ediciones_df,
      ajuste_valvulas     = ajuste_valv_df,
      escenarios          = escenarios_list,
      frecuencias_mv      = frec_mv,
      maduracion_mv       = mad_mv,
      maduracion_turno    = mad_turno,
      porcentajes_rocio   = pct_rocio,
      modo_frecuencia     = modo_frec,
      sensibilidad_floral = sens_floral,
      umbral_avance       = umbral_av,
      elasticidad_frec    = elast_frec
    )
  )

  con <- gzfile(out_file, "wb")
  writeLines(jsonlite::toJSON(bundle, auto_unbox = TRUE, na = "null", digits = 6), con, useBytes = TRUE)
  close(con)

  if (!is.null(out_local) && nzchar(out_local) && dir.exists(dirname(out_local))) {
    tryCatch(file.copy(out_file, out_local, overwrite = TRUE), error = function(e) NULL)
  }
  if (!is.null(out_drive) && nzchar(out_drive) && dir.exists(dirname(out_drive))) {
    tryCatch(file.copy(out_file, out_drive, overwrite = TRUE), error = function(e) NULL)
  }

  elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
  cat(sprintf("OK: Bundle Ajuste Semanal Rust exportado en %.2fs -> %s (%.2f MB) | rutas=%d hist=%d ediciones=%d\n",
              elapsed, out_file, file.info(out_file)$size / 1024 / 1024,
              nrow(df_rutas), nrow(df_hist), nrow(ediciones_df)))
}

if (sys.nframe() == 0) {
  exportar_bundle_ajuste_rust()
}
