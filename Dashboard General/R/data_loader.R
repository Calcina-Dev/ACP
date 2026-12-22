# ==============================================================================
# CARGADOR UNIFICADO DE DATOS MAESTROS, EVALUACIONES Y AJUSTES (SOLO LECTURA)
# Aplica normalización a módulos desagregados (9.1, 9.2, 11.1, 11.2, 13.1, 13.2, 14.1, 14.2)
# en todas las tablas para cruce exacto con el KMZ.
# ==============================================================================

cargar_datos_dashboard <- function(
    base_dir = "d:/ACP",
    app_dir  = "d:/ACP/Dashboard General"
) {
  t0 <- proc.time()[["elapsed"]]

  # 1. KMZ compilado (auto-recompila solo si falta o si el KMZ cambió)
  kmz_src <- file.path(base_dir, "Mapa_Sector_Modulo_Turno_Valvula_corregido.kmz.zip")
  kmz_rds <- file.path(app_dir, "data", "kmz_compilado.rds")
  kmz_json <- file.path(app_dir, "www", "kmz_geometria.json")
  valv_rds <- file.path(base_dir, "Rutas de Cosecha", "valvulas_normalizadas.rds")

  t_kmz0 <- proc.time()[["elapsed"]]
  necesita_compilar <- !file.exists(kmz_rds) || !file.exists(kmz_json) ||
    (file.exists(kmz_src) && file.info(kmz_src)$mtime > file.info(kmz_rds)$mtime)

  if (necesita_compilar) {
    kmz_data <- compilar_kmz_acp(kmz_src, valv_rds, kmz_rds, kmz_json)
  } else {
    kmz_data <- readRDS(kmz_rds)
  }
  t_kmz1 <- proc.time()[["elapsed"]]
  kmz_data$benchmark$rds_load_ms <- round((t_kmz1 - t_kmz0) * 1000, 1)

  # 2. Datos maestros centrales (OneDrive dinámico -> Proyectos R/MASTER_datos_arandano_2026.RData)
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

  ID_DRIVE_MASTER_RDATA <- "1W2OXKfCIXtuOesplFXp4nzLrPpTvkeRc"
  dir_arandano <- resolver_raiz_arandano()
  dir_proy_r   <- file.path(dir_arandano, "Proyectos R")
  dir_est_r    <- file.path(dir_proy_r, "estado_apps")
  maestro_path <- file.path(dir_proy_r, "MASTER_datos_arandano_2026.RData")
  if (!file.exists(maestro_path)) {
    maestro_path <- file.path(base_dir, "Actualizacion data maestra", "MASTER_datos_arandano_2026.RData")
  }
  if (!file.exists(maestro_path)) {
    maestro_path <- file.path(base_dir, "Actualizacion Semanal", "datos_maestros_cosecha_2026.RData")
  }
  if (!file.exists(maestro_path)) {
    maestro_path <- file.path(base_dir, "Actualizacion data maestra", "datos_maestros_cosecha_2026.RData")
  }
  if (!file.exists(maestro_path)) {
    # Entorno nube (shinyapps.io sin G:/ ni D:/): descargar MASTER_datos_arandano_2026.RData por Google Drive ID
    dest_cloud <- file.path(app_dir, "data", "MASTER_datos_arandano_2026.RData")
    if (!dir.exists(dirname(dest_cloud))) dir.create(dirname(dest_cloud), recursive = TRUE, showWarnings = FALSE)
    url_drive <- sprintf(
      "https://drive.usercontent.google.com/download?id=%s&export=download&confirm=t&nocache=%d",
      ID_DRIVE_MASTER_RDATA, as.integer(Sys.time())
    )
    tmp_dl <- tempfile(fileext = ".RData")
    on.exit(unlink(tmp_dl), add = TRUE)
    es_rdata_valido <- function(p) {
      if (!file.exists(p) || file.size(p) < 50000) return(FALSE)
      raw_h <- tryCatch(readBin(p, what = "raw", n = 64), error = function(e) raw(0))
      txt_h <- suppressWarnings(rawToChar(raw_h[raw_h > 0]))
      !grepl("<!DOCTYPE|<html", txt_h, ignore.case = TRUE, useBytes = TRUE)
    }
    ok_dl <- tryCatch({
      res <- httr::GET(url_drive, httr::write_disk(tmp_dl, overwrite = TRUE), httr::timeout(120))
      httr::status_code(res) == 200 && es_rdata_valido(tmp_dl)
    }, error = function(e) FALSE)
    if (!isTRUE(ok_dl)) {
      ok_dl <- tryCatch({
        metodo <- if (capabilities("libcurl")) "libcurl" else "auto"
        download.file(url_drive, destfile = tmp_dl, mode = "wb", method = metodo, quiet = TRUE)
        es_rdata_valido(tmp_dl)
      }, error = function(e) FALSE)
    }
    if (isTRUE(ok_dl)) {
      file.copy(tmp_dl, dest_cloud, overwrite = TRUE)
      message(sprintf("[DASHBOARD CLOUD] MASTER_datos_arandano_2026.RData descargado (%.2f MB)", file.size(dest_cloud) / 1048576))
    }
    maestro_path <- dest_cloud
  }
  env_m <- new.env(parent = emptyenv())
  load(maestro_path, envir = env_m)

  # Catálogo maestro de válvulas desde KMZ para enriquecer cruces
  cat_kmz <- kmz_data$meta %>%
    dplyr::filter(es_valvula) %>%
    dplyr::select(codigo_norm, codigo_raw, Modulo, Turno, Valvula, Variedad, Breeder, Programa, Zona_Clima, Area_Ha)

  # 3. Cosecha histórica y 2026 (normalizada a desagregados)
  df_cosecha <- env_m$df_cosecha %>%
    dplyr::mutate(
      Campana = suppressWarnings(as.integer(Campaña)),
      Semana  = suppressWarnings(as.integer(Semana)),
      Turno_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
      Valv_Num  = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Válvula)))),
      Modulo    = normalizar_modulo_desagregado(Módulo, Turno_Num),
      Turno     = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
      Valvula   = ifelse(is.na(Valv_Num), trimws(as.character(Válvula)), as.character(Valv_Num)),
      codigo_norm = ifelse(!is.na(Modulo) & !is.na(Turno_Num) & !is.na(Valv_Num),
                           homologar_codigo_mapa_acp(paste0("M", Modulo, "-T", Turno_Num, "-V", Valv_Num)), NA_character_),
      Turno     = extraer_turno_desde_codigo(codigo_norm, Turno),
      Variedad  = limpiar_variedad_acp(Variedad),
      es_tb_viv = (toupper(Modulo) %in% c("TEST BLOCK", "VIVERO", "INCUBADORA")) |
                  (Variedad %in% c("ATLAS BLUE", "TEST BLOCK")) |
                  dplyr::coalesce(as.logical(Es_Testblock), FALSE),
      Breeder   = ifelse(es_tb_viv, "Test Block / Vivero", clasificar_breeder_acp(Variedad, mod = Modulo)),
      Programa  = ifelse(es_tb_viv, "Kg vivero varios (Test Block)", clasificar_programa_comercial(Variedad, mod = Modulo)),
      Zona_Clima = asignar_zona_clima_acp(Modulo),
      Kg_Total  = suppressWarnings(as.numeric(`Kg Total`)),
      Area_Ha   = suppressWarnings(as.numeric(`Área`))
    ) %>%
    dplyr::filter(!is.na(Campana), !is.na(Semana))

  # 4. Proyecciones oficiales 2026 (normalizadas a desagregados)
  df_proy_all <- env_m$df_proyecciones %>%
    dplyr::mutate(
      Campana = suppressWarnings(as.integer(Campaña)),
      Semana  = suppressWarnings(as.integer(Semana)),
      Version = suppressWarnings(as.integer(Version)),
      Turno_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
      Modulo  = normalizar_modulo_desagregado(Módulo, Turno_Num),
      Turno   = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
      Variedad = limpiar_variedad_acp(Variedad),
      Breeder  = clasificar_breeder_acp(Variedad, mod = Modulo),
      Programa = clasificar_programa_comercial(Variedad, mod = Modulo),
      Zona_Clima = asignar_zona_clima_acp(Modulo),
      Kg_Proy  = suppressWarnings(as.numeric(Kg_Proy_Turno))
    ) %>%
    dplyr::filter(!is.na(Semana), !is.na(Kg_Proy))

  # Última versión por Campaña-Semana
  max_ver_sem <- df_proy_all %>%
    dplyr::group_by(Campana, Semana) %>%
    dplyr::summarise(Max_Ver = max(Version, na.rm = TRUE), .groups = "drop")

  df_proy_vigente <- df_proy_all %>%
    dplyr::inner_join(max_ver_sem, by = c("Campana", "Semana", "Version" = "Max_Ver"))

  # 5. Ajustes Semanales (SOLO LECTURA — Múltiples escenarios + ajuste activo, priorizando G:/ igual que Ajuste Semanal)
  esc_g <- file.path(dir_est_r, "AJUSTE_escenarios_semanales.rds")
  esc_path <- if (file.exists(esc_g)) esc_g else file.path(base_dir, "Actualizacion Semanal", "escenarios_ajuste_semanal.rds")
  aj_g <- file.path(dir_est_r, "AJUSTE_valvulas_semana.rds")
  aj_act_path <- if (file.exists(aj_g)) aj_g else file.path(base_dir, "Actualizacion Semanal", "ajuste_valvulas_semana.rds")

  ajustes_lista <- list()
  ediciones_esc_lista <- list()
  ajustes_resumen <- tibble::tibble()

  esc_raw <- if (exists("estado_escenarios_ajuste", envir = env_m) && is.data.frame(env_m$estado_escenarios_ajuste)) {
    env_m$estado_escenarios_ajuste
  } else if (file.exists(esc_path)) {
    tryCatch(readRDS(esc_path), error = function(e) NULL)
  } else NULL
  if (is.data.frame(esc_raw) && nrow(esc_raw) > 0) {
    if (TRUE) {
      ajustes_resumen <- esc_raw %>%
        dplyr::transmute(
          Escenario_ID = as.character(Id_Escenario),
          Nombre = as.character(Nombre),
          Campana = suppressWarnings(as.integer(Campaña)),
          Semana = suppressWarnings(as.integer(Semana)),
          Dia_Desde = as.character(Dia_Desde),
          Dia_Hasta = as.character(Dia_Hasta),
          Total_Kg_Ajustados = suppressWarnings(as.numeric(Total_Kg_Ajustados)),
          Total_Kg_Real_Prev = suppressWarnings(as.numeric(Total_Kg_Real_Prev)),
          Cosecha_Ajustada_Tot = suppressWarnings(as.numeric(Cosecha_Ajustada_Tot)),
          Fecha_Creacion = as.POSIXct(Fecha_Creacion)
        )

      for (i in seq_len(nrow(esc_raw))) {
        ed <- esc_raw$Ediciones_Data[[i]]
        if (is.data.frame(ed) && nrow(ed) > 0) {
          ed_norm <- ed %>%
            dplyr::mutate(
              Escenario_ID = as.character(esc_raw$Id_Escenario[i]),
              Escenario_Nombre = as.character(esc_raw$Nombre[i]),
              Dia_Desde_Esc = as.character(esc_raw$Dia_Desde[i]),
              Fecha_Ajuste_Esc = as.POSIXct(esc_raw$Fecha_Creacion[i]),
              Campana = suppressWarnings(as.integer(Campaña)),
              Semana  = suppressWarnings(as.integer(Semana)),
              Turno_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
              Modulo  = normalizar_modulo_desagregado(Módulo, Turno_Num),
              Turno   = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
              Variedad = limpiar_variedad_acp(Variedad),
              Breeder  = clasificar_breeder_acp(Variedad, mod = Modulo),
              Programa = clasificar_programa_comercial(Variedad, mod = Modulo),
              Dia_Asignado = as.character(Campo),
              Kg_Editado = suppressWarnings(as.numeric(Valor))
            ) %>%
            dplyr::filter(!is.na(Kg_Editado), Kg_Editado > 0) %>%
            dplyr::select(Escenario_ID, Escenario_Nombre, Dia_Desde_Esc, Fecha_Ajuste_Esc,
                          Campana, Semana, Modulo, Turno, Variedad, Breeder, Programa,
                          Dia_Asignado, Kg_Editado)
          ediciones_esc_lista[[length(ediciones_esc_lista) + 1]] <- ed_norm
        }

        vd <- esc_raw$Valvulas_Data[[i]]
        if (is.data.frame(vd) && nrow(vd) > 0) {
          vd_norm <- vd %>%
            dplyr::mutate(
              Escenario_ID = as.character(esc_raw$Id_Escenario[i]),
              Escenario_Nombre = as.character(esc_raw$Nombre[i]),
              Fecha_Ajuste_Esc = as.POSIXct(esc_raw$Fecha_Creacion[i]),
              Campana = suppressWarnings(as.integer(Campaña)),
              Semana  = suppressWarnings(as.integer(Semana)),
              Turno_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
              Valv_Num  = suppressWarnings(as.integer(sub("^.*-V0*([0-9]+).*$", "\\1", toupper(as.character(codigo))))),
              Modulo  = normalizar_modulo_desagregado(Módulo, Turno_Num),
              Turno   = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
              Valvula = ifelse(is.na(Valv_Num), NA_character_, as.character(Valv_Num)),
              codigo_norm = ifelse(!is.na(Modulo) & !is.na(Turno_Num) & !is.na(Valv_Num),
                                   paste0("M", Modulo, "-T", Turno_Num, "-V", Valv_Num),
                                   norm_codigo_valvula_acp(codigo)),
              Variedad = limpiar_variedad_acp(Variedad),
              Breeder  = clasificar_breeder_acp(Variedad, mod = Modulo),
              Programa = clasificar_programa_comercial(Variedad, mod = Modulo),
              Kg_Asignado = suppressWarnings(as.numeric(Kg_Asignado)),
              Ha_Asignada = suppressWarnings(as.numeric(Ha_Asignada)),
              Num_Pasada  = dplyr::coalesce(suppressWarnings(as.integer(Num_Pasada)), 1L)
            ) %>%
            dplyr::select(Escenario_ID, Escenario_Nombre, Fecha_Ajuste_Esc, Campana, Semana,
                          Modulo, Turno, Valvula, codigo_norm, Variedad, Breeder, Programa,
                          Dia_Asignado, Num_Pasada, Kg_Asignado, Ha_Asignada,
                          dplyr::any_of(c("Motivo_Ajuste", "Tipo_Asignacion")))
          ajustes_lista[[length(ajustes_lista) + 1]] <- vd_norm
        }
      }
    }
  }

  # Incluir también el ajuste activo más reciente (ajuste_valvulas_semana.rds) como "Ajuste Vigente (Activo)"
  aj_raw <- if (exists("estado_ajuste_valvulas", envir = env_m) && is.data.frame(env_m$estado_ajuste_valvulas)) {
    env_m$estado_ajuste_valvulas
  } else if (file.exists(aj_act_path)) {
    tryCatch(readRDS(aj_act_path), error = function(e) NULL)
  } else NULL
  if (is.data.frame(aj_raw) && nrow(aj_raw) > 0) {
    if (TRUE) {
      aj_norm <- aj_raw %>%
        dplyr::mutate(
          Escenario_ID = paste0("ACTIVO_S", Semana),
          Escenario_Nombre = paste0("Ajuste Activo (Vigente S", Semana, ")"),
          Fecha_Ajuste_Esc = suppressWarnings(as.POSIXct(Fecha_Ajuste)),
          Campana = suppressWarnings(as.integer(Campaña)),
          Semana  = suppressWarnings(as.integer(Semana)),
          Turno_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
          Valv_Num  = suppressWarnings(as.integer(sub("^.*-V0*([0-9]+).*$", "\\1", toupper(as.character(codigo))))),
          Modulo  = normalizar_modulo_desagregado(Módulo, Turno_Num),
          Turno   = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
          Valvula = ifelse(is.na(Valv_Num), NA_character_, as.character(Valv_Num)),
          codigo_norm = ifelse(!is.na(Modulo) & !is.na(Turno_Num) & !is.na(Valv_Num),
                               paste0("M", Modulo, "-T", Turno_Num, "-V", Valv_Num),
                               norm_codigo_valvula_acp(codigo)),
          Variedad = limpiar_variedad_acp(Variedad),
          Breeder  = clasificar_breeder_acp(Variedad, mod = Modulo),
          Programa = clasificar_programa_comercial(Variedad, mod = Modulo),
          Kg_Asignado = suppressWarnings(as.numeric(Kg_Asignado)),
          Ha_Asignada = suppressWarnings(as.numeric(Ha_Asignada)),
          Num_Pasada  = dplyr::coalesce(suppressWarnings(as.integer(Num_Pasada)), 1L)
        ) %>%
        dplyr::select(Escenario_ID, Escenario_Nombre, Fecha_Ajuste_Esc, Campana, Semana,
                      Modulo, Turno, Valvula, codigo_norm, Variedad, Breeder, Programa,
                      Dia_Asignado, Num_Pasada, Kg_Asignado, Ha_Asignada,
                      dplyr::any_of(c("Motivo_Ajuste", "Tipo_Asignacion")))
      ajustes_lista[[length(ajustes_lista) + 1]] <- aj_norm
    }
  }

  df_ajustes_ediciones <- if (length(ediciones_esc_lista) > 0) dplyr::bind_rows(ediciones_esc_lista) else tibble::tibble()

  df_ajustes_valvula <- if (length(ajustes_lista) > 0) {
    dplyr::bind_rows(ajustes_lista) %>%
      dplyr::mutate(
        codigo_norm = homologar_codigo_mapa_acp(codigo_norm),
        Turno = extraer_turno_desde_codigo(codigo_norm, Turno)
      )
  } else {
    tibble::tibble()
  }

  # 6. Conteo Floral y Fruto (2025-2026 para rapidez, normalizado a desagregados)
  df_conteo <- env_m$df_conteo_historico %>%
    dplyr::filter(suppressWarnings(as.integer(Campaña)) >= 2025) %>%
    dplyr::mutate(
      Campana   = suppressWarnings(as.integer(Campaña)),
      Semana    = suppressWarnings(as.integer(Semana)),
      Turno_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
      Valv_Num  = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Valvula)))),
      Modulo    = normalizar_modulo_desagregado(Modulo, Turno_Num),
      Turno     = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
      Valvula   = ifelse(is.na(Valv_Num), trimws(as.character(Valvula)), as.character(Valv_Num)),
      codigo_norm = ifelse(!is.na(Modulo) & !is.na(Turno_Num) & !is.na(Valv_Num),
                           homologar_codigo_mapa_acp(paste0("M", Modulo, "-T", Turno_Num, "-V", Valv_Num)), NA_character_),
      Turno     = extraer_turno_desde_codigo(codigo_norm, Turno),
      Variedad  = limpiar_variedad_acp(Variedad),
      es_tb_viv = (toupper(Modulo) %in% c("TEST BLOCK", "VIVERO", "INCUBADORA")) |
                  (Variedad %in% c("ATLAS BLUE", "TEST BLOCK")),
      Breeder   = ifelse(es_tb_viv, "Test Block / Vivero", clasificar_breeder_acp(Variedad, mod = Modulo)),
      Programa  = ifelse(es_tb_viv, "Kg vivero varios (Test Block)", clasificar_programa_comercial(Variedad, mod = Modulo)),
      Zona_Clima = asignar_zona_clima_acp(Modulo),
      MuestraF_n = pmax(suppressWarnings(as.numeric(MuestraF)), 1, na.rm = TRUE),
      MuestraC_n = pmax(suppressWarnings(as.numeric(MuestraC)), 1, na.rm = TRUE),
      Boton_Pl   = suppressWarnings(as.numeric(Boton)) / MuestraF_n,
      Flor_Pl    = suppressWarnings(as.numeric(Flor)) / MuestraF_n,
      Pequena_Pl = suppressWarnings(as.numeric(`Pequeña`)) / MuestraF_n,
      Verde_Pl   = suppressWarnings(as.numeric(Verde)) / MuestraF_n,
      Fase1_Pl   = suppressWarnings(as.numeric(`Fase 1`)) / MuestraC_n,
      Fase2_Pl   = suppressWarnings(as.numeric(`Fase 2`)) / MuestraC_n,
      Crema_Pl   = suppressWarnings(as.numeric(Crema)) / MuestraC_n,
      Madura_Pl  = suppressWarnings(as.numeric(Madura)) / MuestraC_n,
      Total_Floral_Pl = dplyr::coalesce(Boton_Pl, 0) + dplyr::coalesce(Flor_Pl, 0),
      Total_Fruto_Pl  = dplyr::coalesce(Pequena_Pl, 0) + dplyr::coalesce(Verde_Pl, 0) +
                        dplyr::coalesce(Fase1_Pl, 0) + dplyr::coalesce(Fase2_Pl, 0) +
                        dplyr::coalesce(Crema_Pl, 0) + dplyr::coalesce(Madura_Pl, 0)
    ) %>%
    dplyr::select(Campana, Semana, Modulo, Turno, Valvula, codigo_norm, Variedad, Breeder, Programa, Zona_Clima,
                  Boton_Pl, Flor_Pl, Pequena_Pl, Verde_Pl, Fase1_Pl, Fase2_Pl, Crema_Pl, Madura_Pl,
                  Total_Floral_Pl, Total_Fruto_Pl)

  # 7. Maduración (días calculados + curvas por estado)
  df_maduracion_dias <- env_m$df_dias_maduracion_calculados %>%
    dplyr::mutate(
      Modulo_Raw = trimws(as.character(Módulo)),
      Variedad   = limpiar_variedad_acp(Variedad),
      Dias_Maduracion = suppressWarnings(as.numeric(Dias_Maduracion))
    )

  # Expandir 9 -> 9.1/9.2, 11 -> 11.1/11.2, 13 -> 13.1/13.2, 14 -> 14.1/14.2 para cruce 1:1
  expandir_mad <- function(df_m) {
    out <- list()
    for (i in seq_len(nrow(df_m))) {
      m <- df_m$Modulo_Raw[i]
      targets <- switch(m,
        "9"  = c("9.1", "9.2"),
        "11" = c("11.1", "11.2"),
        "13" = c("13.1", "13.2"),
        "14" = c("14.1", "14.2"),
        m
      )
      for (tg in targets) {
        row_i <- df_m[i, , drop = FALSE]
        row_i$Modulo <- tg
        out[[length(out) + 1]] <- row_i
      }
    }
    dplyr::bind_rows(out) %>%
      dplyr::mutate(
        Breeder  = clasificar_breeder_acp(Variedad, mod = Modulo),
        Programa = clasificar_programa_comercial(Variedad, mod = Modulo)
      )
  }
  df_maduracion_dias <- expandir_mad(df_maduracion_dias)

  # 7b. Días de maduración calibrados por ajuste automático (Turno y Módulo-Variedad)
  mad_turno_path <- file.path(base_dir, "Actualizacion Semanal", "dias_maduracion_turno.rds")
  df_mad_turno_cal <- if (file.exists(mad_turno_path)) {
    tryCatch({
      readRDS(mad_turno_path) %>%
        dplyr::mutate(
          Turno_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
          Modulo    = normalizar_modulo_desagregado(Módulo, Turno_Num),
          Turno     = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
          Variedad  = limpiar_variedad_acp(Variedad),
          Breeder   = clasificar_breeder_acp(Variedad, mod = Modulo),
          Programa  = clasificar_programa_comercial(Variedad, mod = Modulo),
          Dias_Maduracion = suppressWarnings(as.numeric(Dias_Maduracion)),
          Correlacion     = suppressWarnings(as.numeric(Correlacion)),
          Fecha_Calibracion = as.character(Fecha_Calibracion)
        ) %>%
        dplyr::filter(!is.na(Dias_Maduracion), Dias_Maduracion > 0) %>%
        dplyr::select(Modulo, Turno, Variedad, Breeder, Programa, Dias_Maduracion, Correlacion, Fecha_Calibracion)
    }, error = function(e) tibble::tibble())
  } else {
    tibble::tibble()
  }

  mad_mv_path <- file.path(base_dir, "Actualizacion Semanal", "dias_maduracion_modulo_variedad.rds")
  df_mad_mv_cal <- if (file.exists(mad_mv_path)) {
    tryCatch({
      raw_mv <- readRDS(mad_mv_path) %>%
        dplyr::mutate(
          Modulo_Raw = trimws(as.character(Módulo)),
          Variedad   = limpiar_variedad_acp(Variedad),
          Dias_Maduracion = suppressWarnings(as.numeric(Dias_Maduracion))
        ) %>%
        dplyr::filter(!is.na(Dias_Maduracion), Dias_Maduracion > 0)
      expandir_mad(raw_mv)
    }, error = function(e) tibble::tibble())
  } else {
    tibble::tibble()
  }

  df_curvas_mad <- env_m$df_curvas_maduracion %>%
    dplyr::mutate(
      Modulo_Raw = gsub("[^0-9.]", "", as.character(module)),
      Variedad   = limpiar_variedad_acp(variant),
      sojourn_days = suppressWarnings(as.numeric(sojourn_days))
    )

  # 8. Clima semanal (Filtrado 7 y Filtrado 9)
  df_clima <- env_m$df_clima_semanal %>%
    dplyr::mutate(
      Semana = suppressWarnings(as.integer(Semana)),
      AnioISO = suppressWarnings(as.integer(`AñoISO`)),
      Valor = suppressWarnings(as.numeric(Valor)),
      Media_Hist = suppressWarnings(as.numeric(Media_Hist)),
      Delta_Hist = suppressWarnings(as.numeric(Delta_Hist))
    )

  # 9. Cruce Cosecha Real SAP (df_hist_oficial_wide) x Ruta de Cosecha (rutas_cosecha_mapa.rds)
  # Misma lógica de conciliación que Actualizacion Semanal, normalizada a módulos desagregados
  sap_wide_df <- tibble::tibble(
    Campana = integer(), Semana = integer(), codigo_norm = character(),
    Modulo = character(), Turno = character(), Valvula = character(),
    Variedad = character(), Breeder = character(), Programa = character(),
    Kg_SAP = numeric(), Area_SAP = numeric()
  )
  if (!is.null(env_m$df_hist_oficial_wide) && is.data.frame(env_m$df_hist_oficial_wide) && nrow(env_m$df_hist_oficial_wide) > 0) {
    hw <- env_m$df_hist_oficial_wide
    get_num_col <- function(df, pat) {
      m <- grep(pat, names(df), ignore.case = TRUE, value = TRUE)
      if (length(m) == 0) return(rep(0, nrow(df)))
      v <- suppressWarnings(as.numeric(df[[m[1]]]))
      ifelse(is.na(v), 0, v)
    }
    kg_lun_w <- get_num_col(hw, "^Kg_Lunes$")
    kg_mar_w <- get_num_col(hw, "^Kg_Martes$")
    kg_mie_w <- get_num_col(hw, "^Kg_Mi[eé]rcoles$")
    kg_jue_w <- get_num_col(hw, "^Kg_Jueves$")
    kg_vie_w <- get_num_col(hw, "^Kg_Viernes$")
    kg_sab_w <- get_num_col(hw, "^Kg_S[aá]bado$")
    kg_tot_w <- kg_lun_w + kg_mar_w + kg_mie_w + kg_jue_w + kg_vie_w + kg_sab_w

    dias_nom_vec <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado")
    kg_mat_w <- cbind(kg_lun_w, kg_mar_w, kg_mie_w, kg_jue_w, kg_vie_w, kg_sab_w)
    dia_sap_vec <- apply(kg_mat_w, 1, function(r) {
      if (all(r <= 0)) return(NA_character_)
      dias_nom_vec[which.max(r)]
    })

    sap_wide_df <- hw %>%
      dplyr::mutate(
        Campana = suppressWarnings(as.integer(Campaña)),
        Semana  = suppressWarnings(as.integer(Semana)),
        cod_raw = norm_codigo_valvula_acp(Codigo_Valv),
        Turno_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno_Norm)))),
        Valv_Num  = suppressWarnings(as.integer(sub("^.*-V0*([0-9]+).*$", "\\1", cod_raw))),
        Modulo    = normalizar_modulo_desagregado(Módulo_Norm, Turno_Num),
        Turno     = ifelse(is.na(Turno_Num), trimws(as.character(Turno_Norm)), as.character(Turno_Num)),
        Valvula   = ifelse(is.na(Valv_Num), NA_character_, as.character(Valv_Num)),
        codigo_norm = ifelse(!is.na(Modulo) & !is.na(Turno_Num) & !is.na(Valv_Num),
                             homologar_codigo_mapa_acp(paste0("M", Modulo, "-T", Turno_Num, "-V", Valv_Num)),
                             homologar_codigo_mapa_acp(cod_raw)),
        Turno     = extraer_turno_desde_codigo(codigo_norm, Turno),
        Variedad  = limpiar_variedad_acp(Variedad),
        Breeder   = clasificar_breeder_acp(Variedad, mod = Modulo),
        Programa  = clasificar_programa_comercial(Variedad, mod = Modulo),
        Kg_SAP_row = kg_tot_w,
        Kg_Lun_r = kg_lun_w, Kg_Mar_r = kg_mar_w, Kg_Mie_r = kg_mie_w,
        Kg_Jue_r = kg_jue_w, Kg_Vie_r = kg_vie_w, Kg_Sab_r = kg_sab_w,
        Dia_SAP_row = dia_sap_vec,
        Area_SAP_row = suppressWarnings(as.numeric(Area_Ha))
      ) %>%
      dplyr::filter(Campana == 2026, !is.na(Semana), !is.na(codigo_norm), Kg_SAP_row > 0) %>%
      dplyr::group_by(Campana, Semana, codigo_norm) %>%
      dplyr::summarise(
        Modulo   = dplyr::first(Modulo),
        Turno    = dplyr::first(Turno),
        Valvula  = dplyr::first(Valvula),
        Variedad = dplyr::first(Variedad),
        Breeder  = dplyr::first(Breeder),
        Programa = dplyr::first(Programa),
        Kg_SAP   = sum(Kg_SAP_row, na.rm = TRUE),
        Kg_Lun   = sum(Kg_Lun_r, na.rm = TRUE),
        Kg_Mar   = sum(Kg_Mar_r, na.rm = TRUE),
        Kg_Mie   = sum(Kg_Mie_r, na.rm = TRUE),
        Kg_Jue   = sum(Kg_Jue_r, na.rm = TRUE),
        Kg_Vie   = sum(Kg_Vie_r, na.rm = TRUE),
        Kg_Sab   = sum(Kg_Sab_r, na.rm = TRUE),
        Dia_SAP  = dplyr::first(na.omit(Dia_SAP_row)),
        Area_SAP = max(Area_SAP_row, na.rm = TRUE),
        .groups  = "drop"
      ) %>%
      dplyr::mutate(Area_SAP = ifelse(is.finite(Area_SAP) & Area_SAP > 0, Area_SAP, NA_real_))
  }

  ruta_campo_df <- tibble::tibble(
    Campana = integer(), Semana = integer(), codigo_norm = character(),
    Modulo_rc = character(), Turno_rc = character(), Valvula_rc = character(),
    Variedad_rc = character(), Breeder_rc = character(), Programa_rc = character(),
    Ha_Ruta = numeric(), Area_Valv_rc = numeric(), Avance_Pct_rc = numeric()
  )
  ruta_g <- file.path(dir_est_r, "RUTAS_mapa_cosecha.rds")
  ruta_path <- if (file.exists(ruta_g)) ruta_g else file.path(base_dir, "Rutas de Cosecha", "rutas_cosecha_mapa.rds")
  rc_raw <- if (exists("estado_rutas_cosecha", envir = env_m) && is.data.frame(env_m$estado_rutas_cosecha)) {
    env_m$estado_rutas_cosecha
  } else if (file.exists(ruta_path)) {
    tryCatch(readRDS(ruta_path), error = function(e) NULL)
  } else NULL
  if (is.data.frame(rc_raw) && nrow(rc_raw) > 0) {
    if (TRUE) {
      cols_clave_rc <- intersect(c("Campaña", "Semana", "Tipo_Registro", "Num_Pasada", "id"), names(rc_raw))
      if (length(cols_clave_rc) >= 4 && "id" %in% cols_clave_rc) {
        rc_raw <- rc_raw %>%
          dplyr::group_by(dplyr::across(dplyr::all_of(cols_clave_rc))) %>%
          dplyr::slice_tail(n = 1) %>%
          dplyr::ungroup()
      }
      ha_lun_r <- suppressWarnings(as.numeric(rc_raw$Ha_Lunes)); ha_lun_r[is.na(ha_lun_r)] <- 0
      ha_mar_r <- suppressWarnings(as.numeric(rc_raw$Ha_Martes)); ha_mar_r[is.na(ha_mar_r)] <- 0
      ha_mie_r <- suppressWarnings(as.numeric(rc_raw$`Ha_Miércoles`)); ha_mie_r[is.na(ha_mie_r)] <- 0
      ha_jue_r <- suppressWarnings(as.numeric(rc_raw$Ha_Jueves)); ha_jue_r[is.na(ha_jue_r)] <- 0
      ha_vie_r <- suppressWarnings(as.numeric(rc_raw$Ha_Viernes)); ha_vie_r[is.na(ha_vie_r)] <- 0
      ha_sab_r <- suppressWarnings(as.numeric(rc_raw$`Ha_Sábado`)); ha_sab_r[is.na(ha_sab_r)] <- 0
      dias_nom_rc <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado")
      ha_mat_r <- cbind(ha_lun_r, ha_mar_r, ha_mie_r, ha_jue_r, ha_vie_r, ha_sab_r)
      dia_rc_vec <- apply(ha_mat_r, 1, function(r) {
        if (all(r <= 0)) return(NA_character_)
        dias_nom_rc[which.max(r)]
      })
      rc_raw$Dia_Ruta_row <- dia_rc_vec

      ruta_campo_pasada <- rc_raw %>%
        dplyr::filter(suppressWarnings(as.integer(Campaña)) == 2026,
                      Tipo_Registro %in% c("CosechaCampo", "Rectificacion")) %>%
        dplyr::mutate(
          Campana    = suppressWarnings(as.integer(Campaña)),
          Semana     = suppressWarnings(as.integer(Semana)),
          Num_Pasada = dplyr::coalesce(suppressWarnings(as.integer(Num_Pasada)), 1L),
          cod_raw    = norm_codigo_valvula_acp(codigo),
          Turno_Num  = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
          Valv_Num   = suppressWarnings(as.integer(sub("^.*-V0*([0-9]+).*$", "\\1", cod_raw))),
          Modulo_rc  = normalizar_modulo_desagregado(Módulo, Turno_Num),
          codigo_norm = ifelse(!is.na(Modulo_rc) & !is.na(Turno_Num) & !is.na(Valv_Num),
                               homologar_codigo_mapa_acp(paste0("M", Modulo_rc, "-T", Turno_Num, "-V", Valv_Num)),
                               homologar_codigo_mapa_acp(cod_raw)),
          Ha_Row = suppressWarnings(as.numeric(Ha_Total_Prog)),
          Kg_Row = suppressWarnings(as.numeric(Kg_Total_Prog)),
          Ha_Lun_r = dplyr::coalesce(suppressWarnings(as.numeric(Ha_Lunes)), 0),
          Ha_Mar_r = dplyr::coalesce(suppressWarnings(as.numeric(Ha_Martes)), 0),
          Ha_Mie_r = dplyr::coalesce(suppressWarnings(as.numeric(`Ha_Miércoles`)), 0),
          Ha_Jue_r = dplyr::coalesce(suppressWarnings(as.numeric(Ha_Jueves)), 0),
          Ha_Vie_r = dplyr::coalesce(suppressWarnings(as.numeric(Ha_Viernes)), 0),
          Ha_Sab_r = dplyr::coalesce(suppressWarnings(as.numeric(`Ha_Sábado`)), 0)
        ) %>%
        dplyr::filter(!is.na(Semana), !is.na(codigo_norm), !is.na(Ha_Row), Ha_Row > 0) %>%
        dplyr::group_by(Campana, Semana, Num_Pasada, codigo_norm) %>%
        dplyr::summarise(
          Ha_Ruta   = sum(Ha_Row, na.rm = TRUE),
          Kg_Ruta   = sum(Kg_Row, na.rm = TRUE),
          Ha_Lun    = sum(Ha_Lun_r, na.rm = TRUE),
          Ha_Mar    = sum(Ha_Mar_r, na.rm = TRUE),
          Ha_Mie    = sum(Ha_Mie_r, na.rm = TRUE),
          Ha_Jue    = sum(Ha_Jue_r, na.rm = TRUE),
          Ha_Vie    = sum(Ha_Vie_r, na.rm = TRUE),
          Ha_Sab    = sum(Ha_Sab_r, na.rm = TRUE),
          Dia_Ruta  = dplyr::first(na.omit(Dia_Ruta_row)),
          cells_str = dplyr::last(na.omit(as.character(cells_str))),
          .groups   = "drop"
        )

      ruta_campo_df <- rc_raw %>%
        dplyr::filter(suppressWarnings(as.integer(Campaña)) == 2026,
                      Tipo_Registro %in% c("CosechaCampo", "Rectificacion")) %>%
        dplyr::mutate(
          Campana   = suppressWarnings(as.integer(Campaña)),
          Semana    = suppressWarnings(as.integer(Semana)),
          cod_raw   = norm_codigo_valvula_acp(codigo),
          Turno_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
          Valv_Num  = suppressWarnings(as.integer(sub("^.*-V0*([0-9]+).*$", "\\1", cod_raw))),
          Modulo_rc = normalizar_modulo_desagregado(Módulo, Turno_Num),
          Turno_rc  = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
          Valvula_rc = ifelse(is.na(Valv_Num), NA_character_, as.character(Valv_Num)),
          codigo_norm = ifelse(!is.na(Modulo_rc) & !is.na(Turno_Num) & !is.na(Valv_Num),
                               homologar_codigo_mapa_acp(paste0("M", Modulo_rc, "-T", Turno_Num, "-V", Valv_Num)),
                               homologar_codigo_mapa_acp(cod_raw)),
          Turno_rc  = extraer_turno_desde_codigo(codigo_norm, Turno_rc),
          Variedad_rc = limpiar_variedad_acp(Variedad),
          Breeder_rc  = clasificar_breeder_acp(Variedad_rc, mod = Modulo_rc),
          Programa_rc = clasificar_programa_comercial(Variedad_rc, mod = Modulo_rc),
          Ha_Row = suppressWarnings(as.numeric(Ha_Total_Prog)),
          Area_Row = suppressWarnings(as.numeric(`Área`))
        ) %>%
        dplyr::filter(!is.na(Semana), !is.na(codigo_norm), !is.na(Ha_Row), Ha_Row > 0) %>%
        dplyr::group_by(Campana, Semana, codigo_norm) %>%
        dplyr::summarise(
          Modulo_rc    = dplyr::first(Modulo_rc),
          Turno_rc     = dplyr::first(Turno_rc),
          Valvula_rc   = dplyr::first(Valvula_rc),
          Variedad_rc  = dplyr::first(Variedad_rc),
          Breeder_rc   = dplyr::first(Breeder_rc),
          Programa_rc  = dplyr::first(Programa_rc),
          Ha_Ruta      = sum(Ha_Row, na.rm = TRUE),
          Dia_Ruta     = dplyr::first(na.omit(Dia_Ruta_row)),
          Area_Valv_rc = max(Area_Row, na.rm = TRUE),
          .groups      = "drop"
        ) %>%
        dplyr::mutate(
          Area_Valv_rc  = ifelse(is.finite(Area_Valv_rc) & Area_Valv_rc > 0, Area_Valv_rc, NA_real_),
          Avance_Pct_rc = ifelse(!is.na(Area_Valv_rc) & Area_Valv_rc > 0,
                                 pmin(100, (Ha_Ruta / Area_Valv_rc) * 100), NA_real_)
        )
    }
  }

  df_conciliacion <- dplyr::full_join(sap_wide_df, ruta_campo_df, by = c("Campana", "Semana", "codigo_norm")) %>%
    dplyr::mutate(
      Modulo   = dplyr::coalesce(Modulo, Modulo_rc),
      Turno    = dplyr::coalesce(Turno, Turno_rc),
      Valvula  = dplyr::coalesce(Valvula, Valvula_rc),
      Variedad = dplyr::coalesce(Variedad, Variedad_rc),
      Breeder  = dplyr::coalesce(Breeder, Breeder_rc),
      Programa = dplyr::coalesce(Programa, Programa_rc),
      Kg_SAP   = dplyr::coalesce(Kg_SAP, 0),
      Ha_Ruta  = dplyr::coalesce(Ha_Ruta, 0),
      Area_Ref = dplyr::coalesce(Area_Valv_rc, Area_SAP),
      Avance_Pct = ifelse(!is.na(Area_Ref) & Area_Ref > 0 & Ha_Ruta > 0,
                          pmin(100, (Ha_Ruta / Area_Ref) * 100),
                          ifelse(Ha_Ruta > 0, 100, 0)),
      Rend_SAP_Ruta = dplyr::case_when(
        Kg_SAP > 0 & Ha_Ruta > 0 ~ Kg_SAP / Ha_Ruta,
        Kg_SAP > 0 & !is.na(Area_Ref) & Area_Ref > 0 ~ Kg_SAP / Area_Ref,
        TRUE ~ NA_real_
      ),
      Estado_Conciliacion = dplyr::case_when(
        Kg_SAP > 0 & Ha_Ruta > 0 ~ "Conciliado",
        Kg_SAP > 0 & Ha_Ruta == 0 ~ "Solo SAP (Sin Ruta)",
        Kg_SAP == 0 & Ha_Ruta > 0 ~ "Solo Ruta (Sin SAP)",
        TRUE ~ "Sin Registro"
      )
    ) %>%
    dplyr::mutate(
      Dia_Real = dplyr::coalesce(Dia_Ruta, Dia_SAP),
      Kg_Lun = dplyr::coalesce(Kg_Lun, 0), Kg_Mar = dplyr::coalesce(Kg_Mar, 0),
      Kg_Mie = dplyr::coalesce(Kg_Mie, 0), Kg_Jue = dplyr::coalesce(Kg_Jue, 0),
      Kg_Vie = dplyr::coalesce(Kg_Vie, 0), Kg_Sab = dplyr::coalesce(Kg_Sab, 0)
    ) %>%
    dplyr::select(Campana, Semana, codigo_norm, Modulo, Turno, Valvula, Variedad, Breeder, Programa,
                  Kg_SAP, Kg_Lun, Kg_Mar, Kg_Mie, Kg_Jue, Kg_Vie, Kg_Sab,
                  Ha_Ruta, Area_Ref, Avance_Pct, Rend_SAP_Ruta, Dia_Ruta, Dia_SAP, Dia_Real, Estado_Conciliacion)

  # 10. Frecuencia Real de Cosecha (días entre vueltas, mismo algoritmo oficial de Actualizacion Semanal)
  dias_kg_cols <- c("Kg_Lun", "Kg_Mar", "Kg_Mie", "Kg_Jue", "Kg_Vie", "Kg_Sab")
  ev_list <- lapply(seq_along(dias_kg_cols), function(k) {
    col_k <- dias_kg_cols[k]
    df_conciliacion %>%
      dplyr::filter(.data[[col_k]] > 0, !is.na(codigo_norm)) %>%
      dplyr::transmute(
        Campana, Semana, codigo_norm, Modulo, Turno, Valvula, Variedad, Breeder, Programa,
        Dia_Num = k,
        Dia_Abs = (Semana - 1L) * 7L + k,
        Kg = .data[[col_k]]
      )
  })
  ev_all <- dplyr::bind_rows(ev_list)

  df_frecuencia <- if (nrow(ev_all) > 0) {
    ev_all %>%
      dplyr::arrange(codigo_norm, Dia_Abs) %>%
      dplyr::group_by(codigo_norm, Variedad) %>%
      dplyr::mutate(
        nueva_pasada = is.na(dplyr::lag(Dia_Abs)) | (Dia_Abs - dplyr::lag(Dia_Abs)) > 1L,
        pasada_id    = cumsum(nueva_pasada)
      ) %>%
      dplyr::group_by(Campana, Modulo, Turno, Valvula, Variedad, Breeder, Programa, codigo_norm, pasada_id) %>%
      dplyr::summarise(
        Semana      = dplyr::first(Semana),
        Dia_Ini_Abs = min(Dia_Abs),
        Dia_Fin_Abs = max(Dia_Abs),
        Kg          = sum(Kg, na.rm = TRUE),
        .groups     = "drop"
      ) %>%
      dplyr::arrange(codigo_norm, Dia_Ini_Abs) %>%
      dplyr::group_by(codigo_norm, Variedad) %>%
      dplyr::mutate(Frec_Dias = as.numeric(Dia_Ini_Abs - dplyr::lag(Dia_Fin_Abs))) %>%
      dplyr::group_by(codigo_norm, Variedad, Semana) %>%
      dplyr::mutate(num_pasada_sem = dplyr::row_number()) %>%
      dplyr::ungroup() %>%
      dplyr::filter(!is.na(Frec_Dias), Frec_Dias >= 2, Frec_Dias <= 35) %>%
      dplyr::filter(Variedad != "ROCIO" | num_pasada_sem == 1L) %>%
      dplyr::select(Campana, Semana, codigo_norm, Modulo, Turno, Valvula, Variedad, Breeder, Programa, Frec_Dias, Kg)
  } else {
    tibble::tibble(Campana = integer(), Semana = integer(), codigo_norm = character(),
                   Modulo = character(), Turno = character(), Valvula = character(),
                   Variedad = character(), Breeder = character(), Programa = character(),
                   Frec_Dias = numeric(), Kg = numeric())
  }

  frec_g <- file.path(dir_est_r, "AJUSTE_frecuencias_modulo_variedad.rds")
  frec_obj_path <- if (file.exists(frec_g)) frec_g else file.path(base_dir, "Actualizacion Semanal", "frecuencias_modulo_variedad_cosecha.rds")
  raw_f_obj <- if (exists("estado_frecuencias_obj", envir = env_m) && !is.null(env_m$estado_frecuencias_obj)) {
    env_m$estado_frecuencias_obj
  } else if (file.exists(frec_obj_path)) {
    tryCatch(readRDS(frec_obj_path), error = function(e) NULL)
  } else NULL
  df_frec_obj <- if (!is.null(raw_f_obj) && is.data.frame(raw_f_obj) && nrow(raw_f_obj) > 0) {
    tryCatch({
      raw_f <- raw_f_obj %>%
        dplyr::mutate(
          Modulo_Raw = trimws(as.character(Módulo)),
          Variedad   = limpiar_variedad_acp(Variedad),
          Frec_Obj   = suppressWarnings(as.numeric(Frecuencia_Dias))
        ) %>%
        dplyr::filter(!is.na(Frec_Obj), Frec_Obj > 0)
      expandir_mad(raw_f) %>% dplyr::select(Modulo, Variedad, Breeder, Programa, Frec_Obj)
    }, error = function(e) tibble::tibble())
  } else {
    tibble::tibble()
  }

  # 11. Datos detallados de Evaluación de Conteo (Prioriza MASTER_datos_arandano_2026.RData -> conteo_bd_produccion.rds -> Excel)
  conteo_prod_rds  <- file.path(dir_arandano, "Campaña 26-27", "Conteo de Fruta", "conteo_bd_produccion.rds")
  conteo_prod_xlsx <- file.path(dir_arandano, "Campaña 26-27", "Conteo de Fruta", "Conteo_de_Fruta_2026.xlsx")
  conteo_cache_rds <- file.path(app_dir, "data", "conteo_prod_cache_v4.rds")
  conteo_bd_fb     <- file.path(base_dir, "conteo", "conteo_bd_produccion.rds")
  if (!file.exists(conteo_bd_fb)) conteo_bd_fb <- file.path(base_dir, "conteo", "conteo_bd_test.rds")

  parse_fecha_subida_lima <- function(x) {
    if (inherits(x, "POSIXct")) return(as.POSIXct(x, tz = "America/Lima"))
    s <- trimws(as.character(x))
    out <- suppressWarnings(as.POSIXct(s, format = "%d/%m/%Y %H:%M:%S", tz = "America/Lima"))
    miss <- is.na(out) & nzchar(s)
    if (any(miss)) out[miss] <- suppressWarnings(as.POSIXct(s[miss], format = "%Y-%m-%d %H:%M:%S", tz = "America/Lima"))
    miss <- is.na(out) & nzchar(s)
    if (any(miss)) out[miss] <- suppressWarnings(as.POSIXct(s[miss], format = "%d/%m/%Y %H:%M", tz = "America/Lima"))
    out
  }

  normalizar_eval_conteo <- function(raw_df) {
    raw_df %>%
      dplyr::mutate(
        Semana_Num = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Semana)))),
        Turno_Num  = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
        Valv_Num   = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Valvula)))),
        Modulo     = normalizar_modulo_desagregado(Modulo, Turno_Num),
        Turno      = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
        Valvula    = ifelse(is.na(Valv_Num), trimws(as.character(Valvula)), as.character(Valv_Num)),
        codigo_norm = ifelse(!is.na(Modulo) & !is.na(Turno_Num) & !is.na(Valv_Num),
                             homologar_codigo_mapa_acp(paste0("M", Modulo, "-T", Turno_Num, "-V", Valv_Num)), NA_character_),
        Variedad   = limpiar_variedad_acp(VARIEDAD),
        Breeder    = clasificar_breeder_acp(Variedad, mod = Modulo),
        Programa   = clasificar_programa_comercial(Variedad, mod = Modulo),
        DNI_Clean  = trimws(as.character(DNI)),
        Fecha_Eval = suppressWarnings(as.Date(Fecha)),
        Fecha_Subida_dt = parse_fecha_subida_lima(`Fecha Subida`),
        Dia_Clean  = dplyr::case_when(
          grepl("^lun", tolower(as.character(Dia))) ~ "Lunes",
          grepl("^mar", tolower(as.character(Dia))) ~ "Martes",
          grepl("^mi[eé]", tolower(as.character(Dia))) ~ "Miércoles",
          grepl("^jue", tolower(as.character(Dia))) ~ "Jueves",
          grepl("^vie", tolower(as.character(Dia))) ~ "Viernes",
          grepl("^s[aá]b", tolower(as.character(Dia))) ~ "Sábado",
          TRUE ~ "Otro"
        ),
        Tipo_Eval  = trimws(as.character(`Tipo de Evaluación`)),
        Plantas_Eval = dplyr::coalesce(
          suppressWarnings(as.numeric(Muestra)),
          1
        ),
        Plantas_Eval = ifelse(is.na(Plantas_Eval) | Plantas_Eval <= 0, 1, Plantas_Eval),
        Botones_n   = suppressWarnings(as.numeric(`Botones Florales`)),
        Flores_n    = suppressWarnings(as.numeric(Flores)),
        Pequenas_n  = suppressWarnings(as.numeric(`Bayas Pequeñas`)),
        Verdes_n    = suppressWarnings(as.numeric(`Bayas Grandes Verdes`)),
        Fase1_n     = suppressWarnings(as.numeric(`Fase 1`)),
        Fase2_n     = suppressWarnings(as.numeric(`Fase 2`)),
        Cremas_n    = suppressWarnings(as.numeric(`Bayas Cremas`)),
        Maduras_n   = suppressWarnings(as.numeric(`Bayas Maduras`)),
        Cosech_n    = suppressWarnings(as.numeric(`Bayas Cosechables`)),
        Yemas_n     = suppressWarnings(as.numeric(`Yemas Hinchadas`)),
        Total_Floral_n  = dplyr::coalesce(Botones_n, 0) + dplyr::coalesce(Flores_n, 0),
        # Total Órganos explícito sin Yemas Hinchadas ni Bayas Cosechables
        Total_Organos_n = dplyr::coalesce(Botones_n, 0) + dplyr::coalesce(Flores_n, 0) +
                          dplyr::coalesce(Pequenas_n, 0) + dplyr::coalesce(Verdes_n, 0) +
                          dplyr::coalesce(Fase1_n, 0) + dplyr::coalesce(Fase2_n, 0) +
                          dplyr::coalesce(Cremas_n, 0) + dplyr::coalesce(Maduras_n, 0),
        Org_Pl          = ifelse(!is.na(Total_Organos_n) & Plantas_Eval > 0, Total_Organos_n / Plantas_Eval, NA_real_)
      ) %>%
      dplyr::filter(!is.na(Semana_Num), Semana_Num >= 20) %>%
      dplyr::select(Semana = Semana_Num, Dia = Dia_Clean, Fecha = Fecha_Eval, Fecha_Subida_dt,
                    DNI = DNI_Clean, Nombres, Modulo, Turno, Valvula, codigo_norm, Variedad, Breeder, Programa,
                    Punto, Tipo_Eval, Plantas_Eval, Botones_n, Flores_n, Total_Floral_n, Pequenas_n,
                    Verdes_n, Fase1_n, Fase2_n, Cremas_n, Maduras_n, Cosech_n, Yemas_n, Total_Organos_n, Org_Pl)
  }

  df_eval_conteo <- tryCatch({
    if (exists("df_conteo_bd_prod", envir = env_m) && is.data.frame(env_m$df_conteo_bd_prod) && nrow(env_m$df_conteo_bd_prod) > 0) {
      normalizar_eval_conteo(env_m$df_conteo_bd_prod)
    } else if (file.exists(conteo_prod_rds)) {
      normalizar_eval_conteo(readRDS(conteo_prod_rds))
    } else if (file.exists(conteo_prod_xlsx)) {
      src_mtime <- file.info(conteo_prod_xlsx)$mtime
      usar_cache <- file.exists(conteo_cache_rds) && (file.info(conteo_cache_rds)$mtime >= src_mtime)
      if (usar_cache) {
        readRDS(conteo_cache_rds)
      } else {
        df_norm <- normalizar_eval_conteo(readxl::read_excel(conteo_prod_xlsx, sheet = "BD", guess_max = 10000))
        if (!dir.exists(dirname(conteo_cache_rds))) dir.create(dirname(conteo_cache_rds), recursive = TRUE)
        tryCatch(saveRDS(df_norm, conteo_cache_rds), error = function(e) NULL)
        df_norm
      }
    } else if (file.exists(conteo_cache_rds)) {
      readRDS(conteo_cache_rds)
    } else if (file.exists(conteo_bd_fb)) {
      normalizar_eval_conteo(readRDS(conteo_bd_fb))
    } else {
      tibble::tibble()
    }
  }, error = function(e) {
    if (file.exists(conteo_bd_fb)) tryCatch(normalizar_eval_conteo(readRDS(conteo_bd_fb)), error = function(e2) tibble::tibble()) else tibble::tibble()
  })

  prog_g <- file.path(dir_est_r, "CONTEO_programaciones_consolidadas.rds")
  prog_conteo_path <- if (file.exists(prog_g)) prog_g else file.path(base_dir, "conteo", "programaciones_consolidadas.rds")
  p_obj_src <- if (exists("programaciones_consolidadas", envir = env_m) && !is.null(env_m$programaciones_consolidadas)) {
    env_m$programaciones_consolidadas
  } else if (file.exists(prog_conteo_path)) {
    tryCatch(readRDS(prog_conteo_path), error = function(e) NULL)
  } else NULL
  df_prog_conteo <- if (!is.null(p_obj_src)) {
    tryCatch({
      p_obj <- p_obj_src
      p_df  <- if (is.list(p_obj) && is.data.frame(p_obj$data)) p_obj$data else if (is.data.frame(p_obj)) p_obj else tibble::tibble()
      if (nrow(p_df) > 0) {
        p_df %>%
          dplyr::filter(Labor %in% c("Conteo de Fases", "Conteo de Flores")) %>%
          dplyr::mutate(
            Semana_Num = suppressWarnings(as.integer(Semana_Num)),
            Turno_Num  = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Turno)))),
            Valv_Num   = suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(Valvula)))),
            Modulo     = normalizar_modulo_desagregado(Modulo, Turno_Num),
            Turno      = ifelse(is.na(Turno_Num), trimws(as.character(Turno)), as.character(Turno_Num)),
            Valvula    = ifelse(is.na(Valv_Num), trimws(as.character(Valvula)), as.character(Valv_Num)),
            codigo_norm = ifelse(!is.na(Modulo) & !is.na(Turno_Num) & !is.na(Valv_Num),
                                 homologar_codigo_mapa_acp(paste0("M", Modulo, "-T", Turno_Num, "-V", Valv_Num)), NA_character_),
            Variedad   = limpiar_variedad_acp(Variedad),
            Breeder    = clasificar_breeder_acp(Variedad, mod = Modulo),
            Programa   = clasificar_programa_comercial(Variedad, mod = Modulo),
            Dia_Prog   = dplyr::case_when(
              grepl("^lun", tolower(as.character(Dia_Programado))) ~ "Lunes",
              grepl("^mar", tolower(as.character(Dia_Programado))) ~ "Martes",
              grepl("^mi[eé]", tolower(as.character(Dia_Programado))) ~ "Miércoles",
              grepl("^jue", tolower(as.character(Dia_Programado))) ~ "Jueves",
              grepl("^vie", tolower(as.character(Dia_Programado))) ~ "Viernes",
              grepl("^s[aá]b", tolower(as.character(Dia_Programado))) ~ "Sábado",
              TRUE ~ "Otro"
            ),
            Puntos_Prog = suppressWarnings(as.numeric(Puntos_Programados)),
            Muestras_Prog = if ("Muestras_Programadas" %in% names(.)) suppressWarnings(as.numeric(Muestras_Programadas)) else NA_real_,
            Muestra_Prog  = if ("Muestra_Programada" %in% names(.)) trimws(as.character(Muestra_Programada)) else NA_character_,
            Fecha_Prog  = suppressWarnings(as.Date(Fecha_Programada)),
            Tiene_Equipo_Flg = dplyr::coalesce(as.logical(Tiene_Equipo), FALSE),
            Equipo_Txt  = if ("Equipo" %in% names(.)) trimws(as.character(Equipo)) else ifelse(dplyr::coalesce(as.logical(Tiene_Equipo), FALSE), "Si", "No"),
            Lider_Modulo_Txt = if ("Lider_Modulo" %in% names(.)) trimws(as.character(Lider_Modulo)) else NA_character_,
            Trabajador_Txt   = if ("Trabajador" %in% names(.)) trimws(as.character(Trabajador)) else NA_character_
          ) %>%
          dplyr::filter(!is.na(Semana_Num), !is.na(codigo_norm)) %>%
          dplyr::select(Semana = Semana_Num, Modulo, Turno, Valvula, codigo_norm, Variedad,
                        Breeder, Programa, Labor, Dia_Prog, Fecha_Prog, Tiene_Equipo = Tiene_Equipo_Flg,
                        Equipo = Equipo_Txt, Lider_Modulo = Lider_Modulo_Txt, Trabajador = Trabajador_Txt,
                        Puntos_Prog, Muestras_Prog, Muestra_Prog, DNI_Prog = DNI_o_Codigo)
      } else {
        tibble::tibble()
      }
    }, error = function(e) tibble::tibble())
  } else {
    tibble::tibble()
  }

  # Catálogo maestro para filtros en cascada
  catalogo_filtros <- cat_kmz %>%
    dplyr::distinct(Breeder, Programa, Modulo, Turno, Valvula, codigo_norm, Variedad, Zona_Clima) %>%
    dplyr::arrange(Modulo, suppressWarnings(as.numeric(Turno)), suppressWarnings(as.numeric(Valvula)))

  # Semana ISO calendario en curso (hora Perú) y semanas disponibles en 2026
  sem_iso_hoy <- suppressWarnings(as.integer(format(as.POSIXct(Sys.time(), tz = "America/Lima"), "%V")))
  semanas_2026 <- sort(unique(na.omit(c(
    df_cosecha$Semana[df_cosecha$Campana == 2026],
    df_proy_vigente$Semana[df_proy_vigente$Campana == 2026],
    df_ajustes_valvula$Semana[df_ajustes_valvula$Campana == 2026],
    if (nrow(df_prog_conteo) > 0) df_prog_conteo$Semana else integer(0),
    sem_iso_hoy
  ))))
  semanas_2026 <- semanas_2026[order(orden_semana_campana(semanas_2026))]
  semana_actual <- if (!is.na(sem_iso_hoy) && sem_iso_hoy %in% semanas_2026) {
    sem_iso_hoy
  } else {
    max(df_cosecha$Semana[df_cosecha$Campana == 2026], na.rm = TRUE)
  }

  t1 <- proc.time()[["elapsed"]]

  list(
    kmz = kmz_data,
    cosecha = df_cosecha,
    proyecciones_all = df_proy_all,
    proyecciones = df_proy_vigente,
    ajustes_resumen = ajustes_resumen,
    ajustes_ediciones = df_ajustes_ediciones,
    ajustes_valvula = df_ajustes_valvula,
    conteo = df_conteo,
    maduracion_dias = df_maduracion_dias,
    maduracion_turno_cal = df_mad_turno_cal,
    maduracion_mv_cal = df_mad_mv_cal,
    curvas_maduracion = df_curvas_mad,
    clima = df_clima,
    conciliacion = df_conciliacion,
    ruta_pasadas = if (exists("ruta_campo_pasada")) ruta_campo_pasada else tibble::tibble(),
    frecuencia = df_frecuencia,
    frecuencia_obj = df_frec_obj,
    eval_conteo = df_eval_conteo,
    prog_conteo = df_prog_conteo,
    catalogo = catalogo_filtros,
    semanas_2026 = semanas_2026,
    semana_actual = semana_actual,
    metadata = env_m$metadata_actualizacion,
    load_total_ms = round((t1 - t0) * 1000, 1)
  )
}
