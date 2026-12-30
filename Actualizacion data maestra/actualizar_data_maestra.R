# ==============================================================================
# SCRIPT MAESTRO DE ACTUALIZACIÓN DE DATOS (ARÁNDANO 2026)
# Ubicación: D:/ACP/Actualizacion data maestra/actualizar_data_maestra.R
# Propósito:
#    1. Ingestar la cosecha diaria de SAP (Cosecha_SAP_2026_dash.xlsx)
#    2. Integrar datos en df_cosecha (Control Semanal) y df_hist_oficial_wide (Mapa)
#    3. Escanear y consolidar TODAS las proyecciones semanales (V_max de S21 a S44+)
#    4. Unificar todo en un ÚNICO archivo RData para carga instantánea en shinyapps.io y local
# ==============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(readr)
  library(stringi)
  library(dplyr)
  library(tidyr)
  library(lubridate)
})

# Forzar zona horaria de Perú (UTC-5) para consistencia local y en shinyapps.io
Sys.setenv(TZ = "America/Lima")

t_inicio <- lubridate::with_tz(Sys.time(), tzone = "America/Lima")
cat("\n")
cat("==============================================================================\n")
cat("🚀 INICIANDO ACTUALIZACIÓN MAESTRA DE DATOS - COSECHA Y PROYECCIÓN 2026\n")
cat(sprintf("⏰ Hora de inicio (Perú): %s\n", format(t_inicio, "%Y-%m-%d %H:%M:%S")))
cat("==============================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. DEFINICIÓN DE RUTAS Y FUNCIONES AUXILIARES (OneDrive dinámico por usuario)
# ------------------------------------------------------------------------------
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

ruta_drive_raiz  <- resolver_raiz_arandano()
ruta_gdrive_arandano <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano"
ruta_proyectos_r <- file.path(ruta_drive_raiz, "Proyectos R")
ruta_estado_apps <- file.path(ruta_proyectos_r, "estado_apps")

elegir_archivo_mas_reciente <- function(candidatos) {
  candidatos <- unique(candidatos[!is.na(candidatos) & nzchar(candidatos)])
  existentes <- candidatos[file.exists(candidatos)]
  if (length(existentes) == 0) return(NA_character_)
  mtimes <- file.info(existentes)$mtime
  existentes[which.max(mtimes)]
}
cat(sprintf("📁 Raíz OneDrive detectada: %s\n", ruta_drive_raiz))
if (dir.exists(ruta_drive_raiz)) {
  if (!dir.exists(ruta_proyectos_r)) dir.create(ruta_proyectos_r, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(ruta_estado_apps)) dir.create(ruta_estado_apps, recursive = TRUE, showWarnings = FALSE)
}

# Funciones de normalización estándar
normalizar_texto <- function(x) {
  x_str <- toupper(trimws(as.character(x)))
  chartr("ÁÉÍÓÚÜ", "AEIOUU", x_str)
}

limpiar_variedad <- function(x) {
  v <- normalizar_texto(x)
  dplyr::case_when(
    grepl("EB\\s*9\\s*[-_.]\\s*2", v, ignore.case = TRUE) ~ "MAGICA",
    grepl("^MEGA\\s*CRISP|^MEGACRISP", v, ignore.case = TRUE) ~ "MEGA CRISP",
    grepl("^MILAGRO", v, ignore.case = TRUE) ~ "MILAGROS",
    TRUE ~ v
  )
}

norm_codigo_valvula <- function(x) {
  sub("^M0*([0-9]+)[-_]T0*([0-9]+)[-_]V0*([0-9]+)$", "M\\1-T\\2-V\\3", toupper(trimws(as.character(x))))
}

# Subdivisión geométrica de válvulas compuestas por múltiples variedades (ej: M12-T17-V59)
aplicar_particiones_multivariedad <- function(df) {
  ruta_part <- if (exists("ruta_estado_apps")) file.path(ruta_estado_apps, "RUTAS_particiones_multivariedad.rds") else ""
  if (!nzchar(ruta_part) || !file.exists(ruta_part)) ruta_part <- "D:/ACP/Rutas de Cosecha/particiones_multivariedad.rds"
  if (!file.exists(ruta_part) && exists("ruta_drive_raiz")) ruta_part <- file.path(ruta_drive_raiz, "particiones_multivariedad.rds")
  if (!file.exists(ruta_part)) ruta_part <- "particiones_multivariedad.rds"
  if (!file.exists(ruta_part)) return(df)
  parts_def <- tryCatch(readRDS(ruta_part), error = function(e) NULL)
  if (is.null(parts_def) || nrow(parts_def) == 0) return(df)
  
  codigos_part <- unique(parts_def[["codigo"]])
  for (cod in codigos_part) {
    idx_cod <- which(df[["codigo"]] == cod)
    # Solo subdividir si la válvula existe actualmente como 1 registro único original indiviso
    if (length(idx_cod) == 1) {
      row_orig <- df[idx_cod, ]
      parts <- parts_def[parts_def[["codigo"]] == cod, ]
      parts <- parts[order(parts[["orden"]]), ]
      
      sum_ha <- sum(parts[["area_ha"]])
      w_orig <- as.numeric(row_orig[["w"]])
      w_subs <- round(w_orig * (parts[["area_ha"]] / sum_ha), 2)
      diff_w <- w_orig - sum(w_subs)
      w_subs[length(w_subs)] <- w_subs[length(w_subs)] + diff_w
      x_subs <- as.numeric(row_orig[["x"]]) + c(0, cumsum(w_subs)[-length(w_subs)])
      
      sub_rows <- do.call(rbind, lapply(seq_len(nrow(parts)), function(i) {
        r <- row_orig
        var_name <- parts[["variedad"]][i]
        var_tag <- gsub("[^a-zA-Z0-9]", "", var_name)
        
        count_var <- sum(parts[["variedad"]][1:i] == var_name)
        total_var <- sum(parts[["variedad"]] == var_name)
        if (total_var > 1) {
          var_tag <- paste0(var_tag, "_", count_var)
        }
        
        r[["id"]] <- paste0(r[["id"]], "_", var_tag)
        r[["Variedad"]] <- var_name
        r[["Área"]] <- parts[["area_ha"]][i]
        r[["x"]] <- x_subs[i]
        r[["w"]] <- w_subs[i]
        r
      }))
      df <- rbind(df[-idx_cod, ], sub_rows)
    }
  }
  df
}

# Limpiador de texto de Módulo para evitar errores de punto flotante de Excel
limpiar_modulo_str <- function(x) {
  x_chr <- trimws(as.character(x))
  x_num <- suppressWarnings(as.numeric(x_chr))
  ifelse(
    !is.na(x_num),
    sub("\\.0$", "", sprintf("%.1f", round(x_num, 1))),
    x_chr
  )
}

asignar_grupo_modulo <- function(mod_vec) {
  mod_num <- suppressWarnings(as.numeric(sub("\\..*", "", as.character(mod_vec))))
  dplyr::case_when(
    mod_num %in% c(1, 2, 3)         ~ "COSECHA MOD 1,2y3 / 2026",
    mod_num %in% c(4, 5, 6, 7, 12) ~ "COSECHA - LABORES SECTOR 8",
    mod_num %in% c(8, 9, 11)        ~ "REPORTES COSECHA S9",
    mod_num %in% c(10, 13, 14)     ~ "Cosecha M10-M13-M14",
    TRUE                           ~ "OTROS"
  )
}

# Identificador canónico de registros Testblock / Incubadora / Vivero / Sector 4
es_fila_testblock <- function(sector_vec, modulo_vec, tipo_vec = NULL, es_tb_vec = NULL) {
  res <- trimws(as.character(sector_vec)) %in% c("4", "04", "S04", "S4") |
         grepl("test|incub|vivero|block|^tb", as.character(modulo_vec), ignore.case = TRUE)
  if (!is.null(tipo_vec)) {
    res <- res | toupper(trimws(coalesce(as.character(tipo_vec), ""))) == "TESTBLOCK"
  }
  if (!is.null(es_tb_vec)) {
    res <- res | coalesce(as.logical(es_tb_vec), FALSE) |
           toupper(trimws(coalesce(as.character(es_tb_vec), ""))) %in% c("SI", "TRUE", "1")
  }
  coalesce(res, FALSE)
}

# ------------------------------------------------------------------------------
# 2. CARGAR BASE HISTÓRICA MULTICAMPAÑA, CATÁLOGO Y CACHÉ PREVIO
# ------------------------------------------------------------------------------
cat("📂 [1/5] Cargando bases históricas y caché previo...\n")

ruta_rdata_base <- "D:/ACP/Actualizacion data maestra/datos_historicos_arandano.RData"
if (!file.exists(ruta_rdata_base)) {
  ruta_rdata_base <- file.path(ruta_drive_raiz, "datos_historicos_arandano.RData")
}

dir_hist_cosecha <- file.path(ruta_drive_raiz, "Histórico de Cosecha")
dirs_hist_cand <- c(
  dir_hist_cosecha,
  file.path(ruta_gdrive_arandano, "Histórico de Cosecha")
)
cands_bi2 <- unlist(lapply(dirs_hist_cand[dir.exists(dirs_hist_cand)], function(d) {
  list.files(d, pattern = "^BI_Cosecha2.*\\.(xlsx|xls)$", full.names = TRUE, ignore.case = TRUE)
}))
arch_bi_cosecha2 <- elegir_archivo_mas_reciente(cands_bi2)

if (file.exists(ruta_rdata_base)) {
  env_hist <- new.env()
  load(ruta_rdata_base, envir = env_hist)
  
  if (!is.na(arch_bi_cosecha2) && file.exists(arch_bi_cosecha2)) {
    mtime_bi2   <- file.info(arch_bi_cosecha2)$mtime
    mtime_rdata <- file.info(ruta_rdata_base)$mtime
    if (!is.na(mtime_bi2) && !is.na(mtime_rdata) && mtime_bi2 > mtime_rdata) {
      cat(sprintf("   🔄 BI_Cosecha2.xlsx en Drive (%s) es más reciente que el RData base (%s). Sincronizando histórico...\n",
                  format(mtime_bi2, "%Y-%m-%d %H:%M"), format(mtime_rdata, "%Y-%m-%d %H:%M")))
      tryCatch({
        df_bi2_nuevo <- suppressMessages(read_excel(arch_bi_cosecha2))
        if (nrow(df_bi2_nuevo) > 0 && "Campaña" %in% names(df_bi2_nuevo)) {
          env_hist$df_cosecha <- df_bi2_nuevo
          save(list = ls(envir = env_hist), file = "D:/ACP/Actualizacion data maestra/datos_historicos_arandano.RData", envir = env_hist)
          cat(sprintf("   ✔ RData histórico actualizado automáticamente (%d filas en BI_Cosecha2)\n", nrow(df_bi2_nuevo)))
        }
      }, error = function(e) {
        cat(sprintf("   ⚠️ Aviso al leer BI_Cosecha2.xlsx: %s (se usa base previa)\n", e$message))
      })
    }
  }
  df_cosecha      <- env_hist$df_cosecha
  df_tratamientos <- env_hist$df_tratamientos
} else {
  stop("❌ No se encontró datos_historicos_arandano.RData en D:/ACP/Actualizacion data maestra/ ni en Drive")
}

cat(sprintf("   ✔ df_cosecha histórico cargado: %d registros (Campañas: %s)\n", 
            nrow(df_cosecha), paste(sort(unique(df_cosecha$Campaña)), collapse = ", ")))

# Cargar RData maestro previo
ruta_rdata_prev <- file.path(ruta_proyectos_r, "MASTER_datos_arandano_2026.RData")
if (!file.exists(ruta_rdata_prev)) {
  ruta_rdata_prev <- "D:/ACP/Actualizacion data maestra/datos_maestros_cosecha_2026.RData"
}
if (!file.exists(ruta_rdata_prev)) {
  ruta_rdata_prev <- file.path(ruta_drive_raiz, "datos_maestros_cosecha_2026.RData")
}
df_proyecciones_prev    <- tibble()
df_conteo_fruta_prev    <- tibble()
df_manifest_proy_prev   <- tibble()
df_cosecha_prev         <- tibble()
df_sap_homologados_prev <- tibble()

if (file.exists(ruta_rdata_prev)) {
  env_prev <- new.env()
  tryCatch({
    load(ruta_rdata_prev, envir = env_prev)
    if (exists("df_cosecha", envir = env_prev) && is.data.frame(env_prev$df_cosecha)) {
      df_cosecha_prev <- env_prev$df_cosecha
    }
    if (exists("df_sap_homologados", envir = env_prev) && is.data.frame(env_prev$df_sap_homologados)) {
      df_sap_homologados_prev <- env_prev$df_sap_homologados
    }
    if (exists("df_conteo_fruta_semanal", envir = env_prev) && is.data.frame(env_prev$df_conteo_fruta_semanal)) {
      df_conteo_fruta_prev <- env_prev$df_conteo_fruta_semanal
    }
    if (exists("df_proyecciones", envir = env_prev) && is.data.frame(env_prev$df_proyecciones)) {
      df_proyecciones_prev <- env_prev$df_proyecciones %>%
        mutate(
          Modulo_Raw  = limpiar_modulo_str(Modulo_Raw),
          Módulo_join = limpiar_modulo_str(Módulo_join)
        ) %>%
        group_by(Campaña, Semana, Version, Sector, Sector_join, Modulo_Raw, Módulo_join, Módulo, Turno, Turno_join, Variedad, Variedad_join) %>%
        summarise(
          Proyección    = sum(Proyección, na.rm = TRUE),
          Kg_Proy_Turno = Proyección,
          .groups       = "drop"
        )
    }
  
    if (exists("df_manifest_proy", envir = env_prev) && is.data.frame(env_prev$df_manifest_proy)) {
      df_manifest_proy_prev <- env_prev$df_manifest_proy
    } else if (exists("metadata_actualizacion", envir = env_prev) &&
               !is.null(env_prev$metadata_actualizacion$Matriz_Control_Proyecciones)) {
      df_manifest_proy_prev <- env_prev$metadata_actualizacion$Matriz_Control_Proyecciones
    }
  }, error = function(e) NULL)
}

if (nrow(df_cosecha_prev) > 0) {
  sems_base_2026 <- unique(df_cosecha$Semana[df_cosecha$Campaña == 2026])
  df_extra_prev <- df_cosecha_prev %>%
    filter(Campaña == 2026, !Semana %in% sems_base_2026)
  if (nrow(df_extra_prev) > 0) {
    df_cosecha <- bind_rows(df_cosecha, df_extra_prev)
    cat(sprintf("   ✔ Se preservaron %d filas de semanas 2026 previas (%s)\n",
                nrow(df_extra_prev), paste(sort(unique(df_extra_prev$Semana)), collapse = ", ")))
  }
}

# Catálogo de válvulas normalizadas
ruta_valvs <- "D:/ACP/Rutas de Cosecha/valvulas_normalizadas.rds"
if (!file.exists(ruta_valvs)) {
  stop("❌ No se encontró valvulas_normalizadas.rds en D:/ACP/Rutas de Cosecha/")
}
df_valvulas <- readRDS(ruta_valvs) %>%
  filter(!grepl("^S[0-9]", codigo)) %>%
  mutate(
    id          = as.character(id),
    codigo_norm = norm_codigo_valvula(codigo),
    Sector      = case_when(as.character(Módulo) == "12" ~ "9", TRUE ~ as.character(Sector)),
    Módulo      = as.character(suppressWarnings(as.numeric(sub("\\..*", "", as.character(Módulo))))),
    Turno       = as.character(suppressWarnings(as.numeric(Turno))),
    Variedad    = case_when(codigo_norm == "M11-T15-V74" ~ "SEKOYA BEAUTY", codigo_norm == "M11-T19-V55" ~ "SEKOYA POP", TRUE ~ limpiar_variedad(Variedad)),
    color_base  = if ("color_base" %in% names(.)) case_when(codigo_norm == "M11-T15-V74" ~ "#E0F2FE", codigo_norm == "M11-T19-V55" ~ "#FDE68A", TRUE ~ color_base) else "#E0F2FE",
    Área        = suppressWarnings(as.numeric(Área)),
    Grupo       = asignar_grupo_modulo(Módulo)
  )
df_valvulas <- aplicar_particiones_multivariedad(df_valvulas)
cat(sprintf("   ✔ Catálogo de válvulas cargado: %d válvulas activas\n", nrow(df_valvulas)))

# Histórico wide previo
ruta_hist_wide_prev <- "D:/ACP/Rutas de Cosecha/historico_oficial_wide_2026.rds"
tb_hist_flag <- es_fila_testblock(df_cosecha$Sector, df_cosecha$Módulo, df_cosecha$Tipo_Cosecha, df_cosecha$Es_Testblock)
df_cosecha$Es_Testblock <- tb_hist_flag
df_cosecha$Tipo_Cosecha <- ifelse(tb_hist_flag, "Testblock", "Comercial")

df_hist_oficial_wide <- if (file.exists(ruta_hist_wide_prev)) {
  readRDS(ruta_hist_wide_prev) %>%
    filter(
      !trimws(as.character(Sector)) %in% c("4", "04", "S04", "S4"),
      !is.na(Módulo_Norm),
      !grepl("test|incub|vivero|block|^tb|^MNA", paste(Módulo_Norm, Codigo_Valv), ignore.case = TRUE)
    )
} else {
  tibble()
}
cat(sprintf("   ✔ Histórico wide previo cargado: %d registros\n\n", nrow(df_hist_oficial_wide)))

# ------------------------------------------------------------------------------
# 2B. INGESTAR Y ESTANDARIZAR BASE HISTÓRICA DE CONTEO FLORAL (BOTÓN Y FLOR)
# ------------------------------------------------------------------------------
cat("🌸 [1.5/5] Ingestando base histórica de conteo floral (Botón y Flor)...\n")
ruta_conteo_excel <- file.path(ruta_drive_raiz, "Data Histórica", "conteo", "historico_conteo.xlsx")
if (!file.exists(ruta_conteo_excel)) {
  ruta_conteo_excel <- "D:/ACP/Actualizacion data maestra/historico_conteo.xlsx"
}

df_conteo_historico <- if (file.exists(ruta_conteo_excel)) {
  cat(sprintf("   🔄 Leyendo archivo Excel de conteo: %s\n", basename(ruta_conteo_excel)))
  df_c_raw <- suppressMessages(read_excel(ruta_conteo_excel))
  
  # Mapa módulo -> sector del catastro para imputar sectores faltantes
  mapa_sec <- df_valvulas %>% distinct(Módulo, Sector) %>% filter(!is.na(Sector))
  
  df_c_proc <- df_c_raw %>%
    mutate(
      Campaña_Original = as.character(Campaña),
      Campaña = case_when(
        grepl("^21", Campaña) ~ 2021,
        grepl("^22", Campaña) ~ 2022,
        grepl("^23", Campaña) ~ 2023,
        grepl("^24", Campaña) ~ 2024,
        grepl("^25", Campaña) ~ 2025,
        grepl("^26", Campaña) ~ 2026,
        TRUE                  ~ suppressWarnings(as.numeric(Campaña))
      ),
      Año      = suppressWarnings(as.numeric(Año)),
      Semana   = suppressWarnings(as.numeric(Semana)),
      Módulo   = limpiar_modulo_str(Modulo),
      Turno    = suppressWarnings(as.numeric(Turno)),
      Válvula  = suppressWarnings(as.numeric(Valvula)),
      Variedad = limpiar_variedad(Variedad),
      Codigo_Valv = norm_codigo_valvula(sprintf("M%s-T%s-V%s", sub("\\..*", "", as.character(Modulo)), Turno, Valvula)),
      Grupo    = asignar_grupo_modulo(Módulo),
      Boton    = suppressWarnings(as.numeric(coalesce(Boton, 0))),
      Flor     = suppressWarnings(as.numeric(coalesce(Flor, 0))),
      MuestraF = suppressWarnings(as.numeric(coalesce(MuestraF, 15))),
      MuestraF = ifelse(is.na(MuestraF) | MuestraF <= 0, 15, MuestraF),
      Boton_Planta = round(Boton / MuestraF, 2),
      Flor_Planta  = round(Flor / MuestraF, 2),
      Total_Floral = Boton + Flor,
      Total_Floral_Planta = round((Boton + Flor) / MuestraF, 2),
      Fundo    = toupper(trimws(as.character(coalesce(Fundo, "ACP"))))
    ) %>%
    filter(Fundo == "ACP")
  
  # Imputar Sector si está NA o no válido usando catálogo catastral
  sec_imput <- mapa_sec$Sector[match(sub("\\..*", "", df_c_proc$Módulo), mapa_sec$Módulo)]
  df_c_proc$Sector <- ifelse(is.na(df_c_proc$Sector) | df_c_proc$Sector %in% c("TRUE", "FALSE", "", "NA"), sec_imput, as.character(df_c_proc$Sector))
  
  cat(sprintf("   ✔ Conteo floral histórico procesado (Solo Fundo ACP): %d registros | Campañas: %s\n\n",
              nrow(df_c_proc), paste(sort(unique(df_c_proc$Campaña)), collapse = ", ")))
  df_c_proc
} else {
  ruta_conteo_rds <- "D:/ACP/Actualizacion Semanal/historico_conteo.rds"
  if (file.exists(ruta_conteo_rds)) {
    cat(sprintf("   ✔ Cargando conteo histórico desde RDS de respaldo: %s\n\n", basename(ruta_conteo_rds)))
    readRDS(ruta_conteo_rds)
  } else {
    cat("   ⚠️ No se encontró archivo de conteo histórico. Se genera tibble vacío.\n\n")
    tibble()
  }
}



# ------------------------------------------------------------------------------
# 2C. INGESTAR Y PROCESAR CURVAS DE MADURACIÓN DE CAMPO (DÍAS DE MADURACIÓN)
# ------------------------------------------------------------------------------
cat("⏱️ [1.8/5] Ingestando curvas de maduración y calculando días por módulo-variedad...\n")
ruta_mad_csv <- file.path(ruta_drive_raiz, "Data Histórica", "Maduración", "Curvas de Maduracion Campaigns.csv")
if (!file.exists(ruta_mad_csv)) {
  ruta_mad_csv <- "D:/ACP/Actualizacion data maestra/Curvas de Maduracion Campaigns.csv"
}

calcular_maduracion_df <- function(ruta_csv, campana_target = 2026) {
  if (!file.exists(ruta_csv)) return(list(curvas = tibble(), resumen = tibble()))
  
  df_raw <- suppressMessages(read_delim(ruta_csv, delim = ";", locale = locale(encoding = "ISO-8859-1"), show_col_types = FALSE))
  if (nrow(df_raw) == 0) return(list(curvas = tibble(), resumen = tibble()))
  
  # Normalizar estado a Latin-ASCII mayúsculas
  df_raw$state_norm <- toupper(trimws(stringi::stri_trans_general(df_raw$state, "Latin-ASCII")))
  fases_obligatorias <- c("FLOR", "PEQUENA", "VERDE", "INICIO FASE 1", "INICIO FASE 2", "CREMA", "MADURA")
  
  norm_mod_local <- function(m) {
    m_str <- as.character(m)
    m_num <- suppressWarnings(as.numeric(m_str))
    if (!is.na(m_num)) {
      if (m_num == round(m_num)) as.character(as.integer(m_num)) else sprintf("%.1f", m_num)
    } else {
      m_str
    }
  }
  
  df_camp <- df_raw %>%
    filter(Campaign == campana_target | as.character(Campaign) == as.character(campana_target)) %>%
    mutate(
      Modulo = sapply(module, norm_mod_local),
      Variedad = toupper(trimws(as.character(variant)))
    )
  
  if (nrow(df_camp) == 0) return(list(curvas = df_raw, resumen = tibble()))
  
  promos <- df_camp %>%
    group_by(Modulo, Variedad, study_group, trial_start_week) %>%
    summarise(
      fases = list(unique(state_norm)),
      tiene_obligatorias = all(fases_obligatorias %in% unlist(fases)),
      dias_totales = sum(sojourn_days, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(Modulo, Variedad, trial_start_week)
  
  combos <- promos %>% distinct(Modulo, Variedad)
  res_list <- lapply(seq_len(nrow(combos)), function(i) {
    m <- combos$Modulo[i]
    v <- combos$Variedad[i]
    
    df_sub <- promos %>%
      filter(Modulo == m, Variedad == v, tiene_obligatorias) %>%
      arrange(desc(trial_start_week))
    
    if (nrow(df_sub) == 0) return(NULL)
    
    sem_ult <- df_sub$trial_start_week[1]
    dias_ult <- df_sub$dias_totales[1]
    
    # Semana contigua anterior inmediata (separada por 2 semanas: sem_ult - 2)
    sem_ant_esp <- sem_ult - 2
    fila_ant <- df_sub %>% filter(trial_start_week == sem_ant_esp)
    
    if (nrow(fila_ant) > 0) {
      dias_ant <- fila_ant$dias_totales[1]
      dias_final <- as.integer(round(mean(c(dias_ult, dias_ant))))
      tibble(
        Módulo = m,
        Variedad = v,
        Dias_Maduracion = dias_final,
        Semana_Ultima = sem_ult,
        Semana_Penultima = sem_ant_esp,
        Metodo = "Promedio 2 semanas contiguas"
      )
    } else {
      dias_final <- as.integer(round(dias_ult))
      tibble(
        Módulo = m,
        Variedad = v,
        Dias_Maduracion = dias_final,
        Semana_Ultima = sem_ult,
        Semana_Penultima = NA_real_,
        Metodo = "Solo última semana completa"
      )
    }
  })
  
  df_res <- bind_rows(res_list)
  list(curvas = df_raw, resumen = df_res)
}

res_mad <- calcular_maduracion_df(ruta_mad_csv, campana_target = 2026)
df_curvas_maduracion <- res_mad$curvas
df_dias_maduracion_calculados <- res_mad$resumen

if (nrow(df_dias_maduracion_calculados) > 0) {
  cat(sprintf("   ✔ Curvas de maduración procesadas: %d combinaciones calculadas (Campaña 2026)\n\n",
              nrow(df_dias_maduracion_calculados)))
} else {
  cat("   ⚠️ No se pudieron calcular días de maduración desde curvas. Se usará respaldo.\n\n")
}

# ------------------------------------------------------------------------------
# 2D. INGESTAR VARIABLES CLIMÁTICAS SEMANALES (FILTRADO 7 Y FILTRADO 9)
# ------------------------------------------------------------------------------
cat("🌡️ [1.9/5] Ingestando variables climáticas (Filtrado 7 y Filtrado 9)...\n")
rutas_clima_cand <- c(
  file.path(ruta_drive_raiz, "Data Histórica", "Clima", "Variables_Filtrados_7_9.xlsx"),
  "D:/ACP/Variables_Filtrados_7_9.xlsx",
  "D:/ACP/Analisis de Productividad/Variables_Filtrados_7_9.xlsx"
)
ruta_clima_excel <- rutas_clima_cand[file.exists(rutas_clima_cand)][1]
df_clima_semanal <- tibble()
clima_meta_info  <- list(archivo = NA_character_, mtime_str = NA_character_, sem_ultima_real = NA_real_, sem_ultima_temp = NA_real_)

if (!is.na(ruta_clima_excel) && file.exists(ruta_clima_excel)) {
  tryCatch({
    s7 <- suppressMessages(read_excel(ruta_clima_excel, sheet = "Variables_Meteo_Filtrado7"))[, 1:6]
    d7 <- s7[[1]]
    s7_clean <- s7 %>%
      mutate(
        Fecha    = make_date(as.numeric(Año), as.numeric(format(d7, "%m")), as.numeric(format(d7, "%d"))),
        Semana   = pmin(isoweek(Fecha), 52),
        AñoISO   = isoyear(Fecha),
        Zona     = "Filtrado 7",
        Variable = ifelse(Variable == "Temperatura Exterior (°C)", "Temperatura promedio", trimws(as.character(Variable)))
      ) %>%
      filter(!is.na(Fecha), !is.na(Valor)) %>%
      select(Zona, Variable, AñoISO, Semana, Fecha, Valor)
    
    s9 <- suppressMessages(read_excel(ruta_clima_excel, sheet = "Variables_Meteo_Filtrado9"))[, 1:6]
    d9 <- s9[[2]]
    s9_clean <- s9 %>%
      mutate(
        Fecha    = make_date(as.numeric(Año), as.numeric(format(d9, "%m")), as.numeric(format(d9, "%d"))),
        Semana   = pmin(isoweek(Fecha), 52),
        AñoISO   = isoyear(Fecha),
        Zona     = "Filtrado 9",
        Variable = ifelse(Variable == "Temperatura Exterior (°C)", "Temperatura promedio", trimws(as.character(Variable)))
      ) %>%
      filter(!is.na(Fecha), !is.na(Valor)) %>%
      select(Zona, Variable, AñoISO, Semana, Fecha, Valor)
    
    df_cl_all <- bind_rows(s7_clean, s9_clean) %>%
      filter(Variable %in% c("Temperatura promedio", "Temperatura Máxima (°C)", "Temperatura Mínima (°C)", "Radiación (W/m²)"))
    
    df_cl_hist <- df_cl_all %>%
      filter(AñoISO < 2026) %>%
      group_by(Zona, Variable, Semana) %>%
      summarise(Media_Hist = round(mean(Valor, na.rm = TRUE), 2), .groups = "drop")
    
    df_clima_semanal <- df_cl_all %>%
      filter(AñoISO == 2026) %>%
      group_by(Zona, Variable, AñoISO, Semana) %>%
      summarise(Valor = round(mean(Valor, na.rm = TRUE), 2), .groups = "drop") %>%
      left_join(df_cl_hist, by = c("Zona", "Variable", "Semana")) %>%
      mutate(Delta_Hist = round(Valor - Media_Hist, 2))
    
    sem_rad_max <- suppressWarnings(max(df_clima_semanal$Semana[df_clima_semanal$Variable == "Radiación (W/m²)"], na.rm = TRUE))
    sem_tmp_max <- suppressWarnings(max(df_clima_semanal$Semana[df_clima_semanal$Variable == "Temperatura promedio"], na.rm = TRUE))
    clima_meta_info <- list(
      archivo         = basename(ruta_clima_excel),
      mtime_str       = format(file.info(ruta_clima_excel)$mtime, "%d/%m/%Y %H:%M"),
      sem_ultima_real = if (is.finite(sem_rad_max)) sem_rad_max else NA_real_,
      sem_ultima_temp = if (is.finite(sem_tmp_max)) sem_tmp_max else NA_real_
    )
    cat(sprintf("   ✔ Clima 2026 cargado (%s | Mod: %s): %d registros | Última sem real (Rad): S%s | Temp hasta: S%s\n\n",
                clima_meta_info$archivo, clima_meta_info$mtime_str, nrow(df_clima_semanal),
                clima_meta_info$sem_ultima_real, clima_meta_info$sem_ultima_temp))
  }, error = function(e) {
    cat(sprintf("   ⚠️ Aviso al leer clima (%s): %s\n\n", basename(ruta_clima_excel), e$message))
  })
} else {
  cat("   ⚠️ No se encontró Variables_Filtrados_7_9.xlsx. Se omite clima.\n\n")
}



# ------------------------------------------------------------------------------
# 3. INGESTAR Y PROCESAR COSECHA DIARIA DE SAP
# ------------------------------------------------------------------------------
cat("📊 [2/5] Buscando y procesando archivo SAP diario...\n")

cands_sap <- c(
  file.path(ruta_drive_raiz, "Campaña 26-27", "Cosecha", "BI", "Cosecha_SAP_2026_dash.xlsx"),
  file.path(ruta_gdrive_arandano, "Campaña 26-27", "Cosecha", "BI", "Cosecha_SAP_2026_dash.xlsx")
)
ruta_sap <- elegir_archivo_mas_reciente(cands_sap)
tiene_sap <- !is.na(ruta_sap) && file.exists(ruta_sap)

if (tiene_sap) {
  cat(sprintf("   ✔ Archivo SAP más reciente detectado: %s (%s)\n",
              ruta_sap, format(file.info(ruta_sap)$mtime, "%Y-%m-%d %H:%M")))
  
  df_sap_raw <- suppressMessages(read_excel(ruta_sap))
  if ("IDCULTIVO" %in% names(df_sap_raw)) {
    df_sap_raw <- df_sap_raw %>% filter(IDCULTIVO == "AR")
  }
  
  raw_fechas <- df_sap_raw$FECHA
  fechas_parsed <- if (inherits(raw_fechas, "Date")) {
    raw_fechas
  } else if (inherits(raw_fechas, "POSIXt")) {
    as.Date(raw_fechas)
  } else if (is.numeric(raw_fechas)) {
    as.Date(raw_fechas, origin = "1899-12-30")
  } else {
    txt_norm <- gsub("\\.", "/", as.character(raw_fechas))
    suppressWarnings(as.Date(parse_date_time(txt_norm, orders = c("ymd", "dmy", "mdy", "Y-m-d", "Ymd"))))
  }
  
  df_sap_raw$Fecha_Parsed <- fechas_parsed
  df_sap_raw$Semana_ISO   <- lubridate::isoweek(fechas_parsed)
  df_sap_raw$Anio_ISO     <- lubridate::isoyear(fechas_parsed)
  
  semanas_en_sap <- sort(unique(na.omit(df_sap_raw$Semana_ISO)))
  rango_fechas   <- range(na.omit(fechas_parsed))
  cat(sprintf("   ✔ Registros SAP: %d filas | Semanas: %s | Rango: %s a %s\n",
              nrow(df_sap_raw), paste(semanas_en_sap, collapse = ", "),
              format(rango_fechas[1]), format(rango_fechas[2])))
  
  consum_vals <- as.character(df_sap_raw$CONSUMIDOR)
  sec_vec <- suppressWarnings(as.numeric(sub(".*\\bS(\\d+).*", "\\1", consum_vals)))
  mod_vec <- suppressWarnings(as.character(as.numeric(sub(".*\\bM(\\d+).*", "\\1", consum_vals))))
  tur_vec <- suppressWarnings(as.numeric(sub(".*\\bT(\\d+).*", "\\1", consum_vals)))
  
  col_consum_campo <- grep("CONSUMIDOR.*CAMPO|CAMPO.*CONSUMIDOR", names(df_sap_raw), value = TRUE, ignore.case = TRUE)[1]
  es_tb <- if (!is.na(col_consum_campo) && col_consum_campo %in% names(df_sap_raw)) {
    grepl("S04|TB", as.character(df_sap_raw[[col_consum_campo]]), ignore.case = TRUE)
  } else {
    rep(FALSE, nrow(df_sap_raw))
  }
  es_tb <- es_tb | grepl("^TB|\\bS0*4\\b", consum_vals, ignore.case = TRUE)
  tipo_cosecha_vec <- ifelse(es_tb, "Testblock", "Comercial")
  
  # Catálogo único (Módulo, Válvula) -> Código oficial del mapa para homologar turnos mal registrados en SAP
  mapa_mod_val <- df_valvulas %>%
    mutate(
      Mod_Num_Cat = suppressWarnings(as.numeric(sub("^M([0-9]+)-.*", "\\1", codigo_norm))),
      Tur_Num_Cat = suppressWarnings(as.numeric(sub("^M[0-9]+-T([0-9]+)-.*", "\\1", codigo_norm))),
      Val_Num_Cat = suppressWarnings(as.numeric(sub("^M[0-9]+-T[0-9]+-V([0-9]+)$", "\\1", codigo_norm)))
    ) %>%
    filter(!is.na(Mod_Num_Cat), !is.na(Tur_Num_Cat), !is.na(Val_Num_Cat)) %>%
    distinct(Mod_Num_Cat, Val_Num_Cat, codigo_mapa = codigo_norm, Tur_Mapa = Tur_Num_Cat, Sector_Mapa = Sector, Mod_Mapa = Módulo) %>%
    group_by(Mod_Num_Cat, Val_Num_Cat) %>%
    filter(n() == 1) %>%
    ungroup()
  
  # Detectar registros SAP cuyo código M-T-V no existe en el mapa y homologarlos por (Módulo, Válvula)
  mod_valv_raw <- suppressWarnings(as.numeric(sub("^M0*", "", df_sap_raw$MODULO)))
  tur_valv_raw <- suppressWarnings(as.numeric(sub("^T0*", "", df_sap_raw$TURNO)))
  val_valv_raw <- suppressWarnings(as.numeric(sub("^0*", "", coalesce(df_sap_raw$NROVALVULA, df_sap_raw$VALVULA_CAMPO))))
  cod_sap_orig <- ifelse(!is.na(mod_valv_raw) & !is.na(tur_valv_raw) & !is.na(val_valv_raw),
                         sprintf("M%d-T%d-V%d", mod_valv_raw, tur_valv_raw, val_valv_raw),
                         NA_character_)
  
  df_hom_match <- tibble(Mod_Num_Cat = mod_valv_raw, Val_Num_Cat = val_valv_raw) %>%
    left_join(mapa_mod_val, by = c("Mod_Num_Cat", "Val_Num_Cat"))
  
  fue_homologado <- !es_tb &
                    !is.na(cod_sap_orig) &
                    !(cod_sap_orig %in% df_valvulas$codigo_norm) &
                    !is.na(df_hom_match$codigo_mapa)
  
  tur_vec_hom <- ifelse(fue_homologado, df_hom_match$Tur_Mapa, tur_vec)
  sec_vec_hom <- ifelse(fue_homologado & !is.na(suppressWarnings(as.numeric(df_hom_match$Sector_Mapa))),
                        suppressWarnings(as.numeric(df_hom_match$Sector_Mapa)),
                        sec_vec)
  
  df_sap_raw$Codigo_SAP_Original <- cod_sap_orig
  df_sap_raw$Turno_SAP_Original  <- tur_valv_raw
  df_sap_raw$Codigo_Mapa_Hom     <- ifelse(fue_homologado, df_hom_match$codigo_mapa, cod_sap_orig)
  df_sap_raw$Turno_Mapa_Hom      <- ifelse(fue_homologado, df_hom_match$Tur_Mapa, tur_valv_raw)
  df_sap_raw$Sector_Mapa_Hom     <- df_hom_match$Sector_Mapa
  df_sap_raw$Modulo_Mapa_Hom     <- df_hom_match$Mod_Mapa
  df_sap_raw$Fue_Homologado      <- fue_homologado
  
  df_sap_turno <- df_sap_raw %>%
    mutate(
      Fecha        = Fecha_Parsed,
      Real         = suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(PESONETO)))),
      Sector       = ifelse(es_tb, 4, sec_vec_hom),
      Módulo       = ifelse(es_tb, "Test Block", mod_vec),
      Turno        = ifelse(es_tb, 0, tur_vec_hom),
      Variedad     = limpiar_variedad(sub("^.*\\|\\s*", "", as.character(VARIEDAD))),
      Semana       = Semana_ISO,
      Campaña      = 2026,
      Tipo_Cosecha = tipo_cosecha_vec,
      Es_Testblock = es_tb
    ) %>%
    filter(!is.na(Real), Real > 0, !is.na(Fecha)) %>%
    mutate(
      Sector = ifelse(!Es_Testblock & Variedad == "ROCIO" & Módulo == "8", 3, Sector),
      Módulo = case_when(
        Es_Testblock                           ~ "Test Block",
        Módulo == "9" & between(Turno, 1, 11)  ~ "9.2",
        Módulo == "9" & Turno >= 12            ~ "9.1",
        Módulo == "11" & between(Turno, 1, 12) ~ "11.1",
        Módulo == "11" & Turno >= 13           ~ "11.2",
        Módulo == "13" & between(Turno, 1, 9)  ~ "13.1",
        Módulo == "13" & Turno >= 10           ~ "13.2",
        Módulo == "14" & between(Turno, 1, 8)  ~ "14.1",
        Módulo == "14" & Turno >= 9            ~ "14.2",
        Variedad == "ROCIO" & Módulo == "8"    ~ "13.2",
        TRUE                                   ~ Módulo
      )
    ) %>%
    group_by(Fecha, Campaña, Semana, Sector, Módulo, Turno, Variedad, Tipo_Cosecha) %>%
    summarise(
      `Kg Total`   = sum(Real, na.rm = TRUE),
      Es_Testblock = any(Es_Testblock),
      .groups      = "drop"
    )
  
  fechas_sap_unicas <- unique(df_sap_turno$Fecha)
  df_cosecha <- df_cosecha %>%
    filter(!(Campaña == 2026 & as.Date(Fecha) %in% fechas_sap_unicas)) %>%
    bind_rows(df_sap_turno)
  
  tb_flag_all <- es_fila_testblock(df_cosecha$Sector, df_cosecha$Módulo, df_cosecha$Tipo_Cosecha, df_cosecha$Es_Testblock)
  df_cosecha$Es_Testblock <- tb_flag_all
  df_cosecha$Tipo_Cosecha <- ifelse(tb_flag_all, "Testblock", "Comercial")
  
  kg_comercial_sap <- sum(df_sap_turno$`Kg Total`[df_sap_turno$Tipo_Cosecha == "Comercial"], na.rm = TRUE)
  kg_testblock_sap <- sum(df_sap_turno$`Kg Total`[df_sap_turno$Tipo_Cosecha == "Testblock"], na.rm = TRUE)
  cat(sprintf("   ✔ df_cosecha actualizado con SAP: %d grupos (Comercial: %.1f Kg | Testblock: %.1f Kg)\n",
              nrow(df_sap_turno), kg_comercial_sap, kg_testblock_sap))
  
  df_sap_valvs_raw <- df_sap_raw %>%
    mutate(
      Fecha_Date          = Fecha_Parsed,
      Semana              = Semana_ISO,
      Dia_Num             = lubridate::wday(Fecha_Date, week_start = 1),
      Kg                  = suppressWarnings(as.numeric(PESONETO)),
      Mod_Num             = suppressWarnings(as.numeric(sub("^M0*", "", MODULO))),
      Tur_Num             = ifelse(Fue_Homologado, Turno_Mapa_Hom, suppressWarnings(as.numeric(sub("^T0*", "", TURNO)))),
      Val_Num             = suppressWarnings(as.numeric(sub("^0*", "", coalesce(NROVALVULA, VALVULA_CAMPO)))),
      codigo_norm         = ifelse(Fue_Homologado, Codigo_Mapa_Hom, sprintf("M%d-T%d-V%d", Mod_Num, Tur_Num, Val_Num)),
      Variedad            = limpiar_variedad(sub("^.*\\|\\s*", "", as.character(VARIEDAD))),
      Tipo_Cosecha        = tipo_cosecha_vec,
      Es_Testblock        = es_tb
    ) %>%
    filter(!is.na(Kg), Kg > 0, !is.na(Mod_Num), !is.na(Tur_Num), !is.na(Val_Num), !is.na(Dia_Num))
  
  # Consolidar bitácora de válvulas SAP homologadas al código oficial del mapa (preservando el código SAP original)
  df_sap_homologados_act <- df_sap_valvs_raw %>%
    filter(!Es_Testblock, Fue_Homologado) %>%
    mutate(
      dia_col = case_when(
        Dia_Num == 1 ~ "Lunes",
        Dia_Num == 2 ~ "Martes",
        Dia_Num == 3 ~ "Miércoles",
        Dia_Num == 4 ~ "Jueves",
        Dia_Num == 5 ~ "Viernes",
        Dia_Num %in% c(6, 7) ~ "Sábado",
        TRUE ~ "Otro"
      )
    ) %>%
    filter(dia_col != "Otro") %>%
    group_by(
      Semana,
      Sector = as.character(Sector_Mapa_Hom),
      Módulo = as.character(Modulo_Mapa_Hom),
      Codigo_SAP_Original,
      Codigo_Mapa = codigo_norm,
      Turno_SAP = Turno_SAP_Original,
      Turno_Mapa = Tur_Num,
      Valvula = Val_Num,
      Variedad,
      dia_col
    ) %>%
    summarise(Kg_Dia = sum(Kg, na.rm = TRUE), Reg_Dia = n(), .groups = "drop") %>%
    group_by(Semana, Sector, Módulo, Codigo_SAP_Original, Codigo_Mapa, Turno_SAP, Turno_Mapa, Valvula, Variedad) %>%
    summarise(
      Campaña        = 2026,
      Registros      = sum(Reg_Dia, na.rm = TRUE),
      Kg_Homologados = round(sum(Kg_Dia, na.rm = TRUE), 2),
      Dias_SAP       = paste(sprintf("%s (%.1f kg)", dia_col, Kg_Dia), collapse = ", "),
      Motivo         = sprintf("Turno SAP (T%d) homologado a Turno Mapa (T%d)", first(Turno_SAP), first(Turno_Mapa)),
      .groups        = "drop"
    ) %>%
    select(Campaña, Semana, Sector, Módulo, Codigo_SAP_Original, Codigo_Mapa, Turno_SAP, Turno_Mapa, Valvula, Variedad, Registros, Kg_Homologados, Dias_SAP, Motivo) %>%
    arrange(Semana, Codigo_SAP_Original)
  
  if (nrow(df_sap_homologados_prev) > 0) {
    df_sap_homologados <- df_sap_homologados_prev %>%
      filter(!Semana %in% semanas_en_sap) %>%
      bind_rows(df_sap_homologados_act)
  } else {
    df_sap_homologados <- df_sap_homologados_act
  }
  
  if (nrow(df_sap_homologados_act) > 0) {
    cat(sprintf("   🔄 HOMOLOGACIÓN SAP -> MAPA: %d código(s) SAP homologados (%.2f Kg preservando código original):\n",
                nrow(df_sap_homologados_act), sum(df_sap_homologados_act$Kg_Homologados, na.rm = TRUE)))
    for (idx_hm in seq_len(nrow(df_sap_homologados_act))) {
      cat(sprintf("      ↪ Sem %d | %s -> %s (%s): %.2f Kg (%d reg)\n",
                  df_sap_homologados_act$Semana[idx_hm],
                  df_sap_homologados_act$Codigo_SAP_Original[idx_hm],
                  df_sap_homologados_act$Codigo_Mapa[idx_hm],
                  df_sap_homologados_act$Variedad[idx_hm],
                  df_sap_homologados_act$Kg_Homologados[idx_hm],
                  df_sap_homologados_act$Registros[idx_hm]))
    }
  } else {
    cat("   ✔ Homologación SAP -> Mapa: 0 códigos requerían corrección de turno.\n")
  }
  
  kg_domingo <- sum(df_sap_valvs_raw$Kg[df_sap_valvs_raw$Dia_Num == 7], na.rm = TRUE)
  if (kg_domingo > 0) {
    cat(sprintf("   ⚠️ Aviso: Se detectaron %.1f Kg cosechados en día Domingo en SAP; se acumularán en 'Sábado'.\n", kg_domingo))
  }
  
  df_sap_valvs <- df_sap_valvs_raw %>%
    filter(!Es_Testblock) %>%
    mutate(
      dia_col = case_when(
        Dia_Num == 1 ~ "Lunes",
        Dia_Num == 2 ~ "Martes",
        Dia_Num == 3 ~ "Miércoles",
        Dia_Num == 4 ~ "Jueves",
        Dia_Num == 5 ~ "Viernes",
        Dia_Num %in% c(6, 7) ~ "Sábado",
        TRUE ~ "Otro"
      )
    ) %>%
    filter(dia_col != "Otro")
  
  auditoria_sap_huerfanas <- df_sap_valvs %>%
    filter(!Es_Testblock, !codigo_norm %in% df_valvulas$codigo_norm) %>%
    group_by(Semana, codigo_norm) %>%
    summarise(Kg_Huerfanos = round(sum(Kg, na.rm = TRUE), 2), Filas = n(), .groups = "drop")
  
  if (nrow(auditoria_sap_huerfanas) > 0) {
    cat(sprintf("   ⚠️ ALERTA: %d válvula(s) en SAP NO existen en el catálogo del mapa (%.1f Kg sin polígono):\n",
                nrow(auditoria_sap_huerfanas), sum(auditoria_sap_huerfanas$Kg_Huerfanos)))
    for (idx_h in seq_len(nrow(auditoria_sap_huerfanas))) {
      cat(sprintf("      ❌ Sem %d | %s -> %.1f Kg (%d reg)\n",
                  auditoria_sap_huerfanas$Semana[idx_h],
                  auditoria_sap_huerfanas$codigo_norm[idx_h],
                  auditoria_sap_huerfanas$Kg_Huerfanos[idx_h],
                  auditoria_sap_huerfanas$Filas[idx_h]))
    }
  } else {
    cat("   ✔ Auditoría SAP vs Mapa: 100% de las válvulas SAP existen en el mapa (0.0 Kg huérfanos)\n")
  }
  
  resumen_sap_wide <- df_sap_valvs %>%
    group_by(Semana, codigo_norm, Variedad, dia_col) %>%
    summarise(Kg_Dia = sum(Kg, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = dia_col, values_from = Kg_Dia, values_fill = 0, names_prefix = "Kg_")
  
  for (cd in c("Kg_Lunes", "Kg_Martes", "Kg_Miércoles", "Kg_Jueves", "Kg_Viernes", "Kg_Sábado")) {
    if (!cd %in% names(resumen_sap_wide)) resumen_sap_wide[[cd]] <- 0
  }
  
  codigos_multi <- df_valvulas %>%
    group_by(codigo_norm) %>%
    filter(n() > 1) %>%
    pull(codigo_norm) %>%
    unique()
  
  df_valv_multi <- df_valvulas %>%
    filter(codigo_norm %in% codigos_multi) %>%
    select(codigo_norm, Variedad, Sector, Módulo, Turno, Área)
  
  df_valv_uni <- df_valvulas %>%
    filter(!codigo_norm %in% codigos_multi) %>%
    distinct(codigo_norm, .keep_all = TRUE) %>%
    select(codigo_norm, Variedad_Cat = Variedad, Sector, Módulo, Turno, Área)
  
  df_multi <- resumen_sap_wide %>%
    filter(codigo_norm %in% codigos_multi) %>%
    inner_join(df_valv_multi, by = c("codigo_norm", "Variedad")) %>%
    group_by(Semana, codigo_norm, Variedad) %>%
    mutate(
      prop_sub = Área / pmax(0.0001, sum(Área)),
      across(starts_with("Kg_"), ~ round(. * prop_sub, 2))
    ) %>%
    select(-prop_sub) %>%
    ungroup()
  
  df_uni <- resumen_sap_wide %>%
    filter(!codigo_norm %in% codigos_multi) %>%
    inner_join(df_valv_uni, by = "codigo_norm") %>%
    mutate(Variedad = coalesce(Variedad_Cat, Variedad)) %>%
    select(-Variedad_Cat)
  
  df_sap_wide_full <- bind_rows(df_multi, df_uni) %>%
    mutate(
      Campaña       = 2026,
      Pasada        = 1,
      Sector        = suppressWarnings(as.numeric(Sector)),
      Módulo_Norm   = as.character(Módulo),
      Turno_Norm    = as.character(Turno),
      Codigo_Valv   = codigo_norm,
      Variedad      = as.character(Variedad),
      Area_Ha       = suppressWarnings(as.numeric(Área)),
      Kg_Total_Sem  = round(Kg_Lunes + Kg_Martes + Kg_Miércoles + Kg_Jueves + Kg_Viernes + Kg_Sábado, 3),
      Pct_Lunes     = ifelse(Kg_Total_Sem > 0, round((Kg_Lunes / Kg_Total_Sem) * 100), 0),
      Pct_Martes    = ifelse(Kg_Total_Sem > 0, round((Kg_Martes / Kg_Total_Sem) * 100), 0),
      Pct_Miércoles = ifelse(Kg_Total_Sem > 0, round((Kg_Miércoles / Kg_Total_Sem) * 100), 0),
      Pct_Jueves    = ifelse(Kg_Total_Sem > 0, round((Kg_Jueves / Kg_Total_Sem) * 100), 0),
      Pct_Viernes   = ifelse(Kg_Total_Sem > 0, round((Kg_Viernes / Kg_Total_Sem) * 100), 0),
      Pct_Sábado    = ifelse(Kg_Total_Sem > 0, round((Kg_Sábado / Kg_Total_Sem) * 100), 0)
    )
  
  if (nrow(df_sap_wide_full) > 0) {
    mat_kg  <- as.matrix(df_sap_wide_full[, c("Kg_Lunes", "Kg_Martes", "Kg_Miércoles", "Kg_Jueves", "Kg_Viernes", "Kg_Sábado")])
    mat_pct <- as.matrix(df_sap_wide_full[, c("Pct_Lunes", "Pct_Martes", "Pct_Miércoles", "Pct_Jueves", "Pct_Viernes", "Pct_Sábado")])
    for (r_i in seq_len(nrow(mat_pct))) {
      if (df_sap_wide_full$Kg_Total_Sem[r_i] > 0) {
        diff_pct <- 100 - sum(mat_pct[r_i, ])
        if (diff_pct != 0) {
          idx_max <- which.max(mat_kg[r_i, ])
          mat_pct[r_i, idx_max] <- mat_pct[r_i, idx_max] + diff_pct
        }
      }
    }
    df_sap_wide_full$Pct_Lunes     <- mat_pct[, 1]
    df_sap_wide_full$Pct_Martes    <- mat_pct[, 2]
    df_sap_wide_full$Pct_Miércoles <- mat_pct[, 3]
    df_sap_wide_full$Pct_Jueves    <- mat_pct[, 4]
    df_sap_wide_full$Pct_Viernes   <- mat_pct[, 5]
    df_sap_wide_full$Pct_Sábado    <- mat_pct[, 6]
  }
  
  df_sap_wide_full <- df_sap_wide_full %>%
    mutate(
      Ha_Lunes      = round(Area_Ha * (Pct_Lunes / 100), 2),
      Ha_Martes     = round(Area_Ha * (Pct_Martes / 100), 2),
      Ha_Miércoles  = round(Area_Ha * (Pct_Miércoles / 100), 2),
      Ha_Jueves     = round(Area_Ha * (Pct_Jueves / 100), 2),
      Ha_Viernes    = round(Area_Ha * (Pct_Viernes / 100), 2),
      Ha_Sábado     = round(Area_Ha * (Pct_Sábado / 100), 2),
      Ha_Total_Sem  = Area_Ha,
      Modo          = "Cosecha Oficial",
      Evaluador     = "Sistema Packing Oficial SAP",
      Fecha_Hora    = format(lubridate::with_tz(Sys.time(), tzone = "America/Lima"), "%Y-%m-%d %H:%M:%S")
    ) %>%
    select(
      Campaña, Semana, Pasada, Sector, Módulo_Norm, Turno_Norm, Codigo_Valv, Variedad, Area_Ha,
      Kg_Miércoles, Kg_Viernes, Kg_Jueves, Kg_Martes, Kg_Lunes, Kg_Sábado, Kg_Total_Sem,
      Pct_Lunes, Pct_Martes, Pct_Miércoles, Pct_Jueves, Pct_Viernes, Pct_Sábado,
      Ha_Lunes, Ha_Martes, Ha_Miércoles, Ha_Jueves, Ha_Viernes, Ha_Sábado, Ha_Total_Sem,
      Modo, Evaluador, Fecha_Hora
    )
  
  if (nrow(df_hist_oficial_wide) > 0) {
    # Actualización incremental POR DÍA (igual que df_cosecha):
    # Si el Excel SAP trae un corte parcial de una semana (ej. solo Lun-Mar de S51),
    # solo se reemplazan las columnas Kg_<Dia> de los días presentes en SAP para esa semana,
    # preservando los días ya cargados previamente (ej. Mié-Vie).
    cols_kg_dias <- c("Kg_Lunes", "Kg_Martes", "Kg_Miércoles", "Kg_Jueves", "Kg_Viernes", "Kg_Sábado")
    dias_por_sem <- df_sap_valvs %>%
      distinct(Semana, dia_col)

    hist_otras_sems <- df_hist_oficial_wide %>%
      filter(!(Campaña == 2026 & Semana %in% semanas_en_sap))

    hist_sems_act <- lapply(semanas_en_sap, function(sem_i) {
      dias_i <- dias_por_sem$dia_col[dias_por_sem$Semana == sem_i]
      cols_reemplazar <- intersect(paste0("Kg_", dias_i), cols_kg_dias)

      prev_i <- df_hist_oficial_wide %>%
        filter(Campaña == 2026, Semana == sem_i)
      new_i <- df_sap_wide_full %>%
        filter(Campaña == 2026, Semana == sem_i)

      if (nrow(prev_i) == 0) return(new_i)

      # Poner en 0 solo los días que vienen en el SAP actual para esta semana
      for (ck in cols_reemplazar) {
        if (ck %in% names(prev_i)) prev_i[[ck]] <- 0
      }

      comb_i <- bind_rows(
        prev_i %>% mutate(.src_ord = 1L),
        new_i  %>% mutate(.src_ord = 2L)
      ) %>%
        arrange(.src_ord) %>%
        group_by(Campaña, Semana, Pasada, Codigo_Valv, Variedad) %>%
        summarise(
          Sector       = last(Sector),
          Módulo_Norm  = last(Módulo_Norm),
          Turno_Norm   = last(Turno_Norm),
          Area_Ha      = last(Area_Ha),
          Kg_Lunes     = round(sum(Kg_Lunes, na.rm = TRUE), 3),
          Kg_Martes    = round(sum(Kg_Martes, na.rm = TRUE), 3),
          Kg_Miércoles = round(sum(Kg_Miércoles, na.rm = TRUE), 3),
          Kg_Jueves    = round(sum(Kg_Jueves, na.rm = TRUE), 3),
          Kg_Viernes   = round(sum(Kg_Viernes, na.rm = TRUE), 3),
          Kg_Sábado    = round(sum(Kg_Sábado, na.rm = TRUE), 3),
          Modo         = last(Modo),
          Evaluador    = last(Evaluador),
          Fecha_Hora   = last(Fecha_Hora),
          .groups      = "drop"
        ) %>%
        mutate(
          Kg_Total_Sem  = round(Kg_Lunes + Kg_Martes + Kg_Miércoles + Kg_Jueves + Kg_Viernes + Kg_Sábado, 3)
        ) %>%
        filter(Kg_Total_Sem > 0) %>%
        mutate(
          Pct_Lunes     = round((Kg_Lunes / Kg_Total_Sem) * 100),
          Pct_Martes    = round((Kg_Martes / Kg_Total_Sem) * 100),
          Pct_Miércoles = round((Kg_Miércoles / Kg_Total_Sem) * 100),
          Pct_Jueves    = round((Kg_Jueves / Kg_Total_Sem) * 100),
          Pct_Viernes   = round((Kg_Viernes / Kg_Total_Sem) * 100),
          Pct_Sábado    = round((Kg_Sábado / Kg_Total_Sem) * 100)
        )

      if (nrow(comb_i) > 0) {
        m_kg  <- as.matrix(comb_i[, cols_kg_dias, drop = FALSE])
        m_pct <- as.matrix(comb_i[, c("Pct_Lunes", "Pct_Martes", "Pct_Miércoles", "Pct_Jueves", "Pct_Viernes", "Pct_Sábado"), drop = FALSE])
        for (r_i in seq_len(nrow(m_pct))) {
          diff_p <- 100 - sum(m_pct[r_i, ])
          if (diff_p != 0) {
            idx_m <- which.max(m_kg[r_i, ])
            m_pct[r_i, idx_m] <- m_pct[r_i, idx_m] + diff_p
          }
        }
        comb_i$Pct_Lunes     <- m_pct[, 1]
        comb_i$Pct_Martes    <- m_pct[, 2]
        comb_i$Pct_Miércoles <- m_pct[, 3]
        comb_i$Pct_Jueves    <- m_pct[, 4]
        comb_i$Pct_Viernes   <- m_pct[, 5]
        comb_i$Pct_Sábado    <- m_pct[, 6]
      }

      comb_i %>%
        mutate(
          Ha_Lunes      = round(Area_Ha * (Pct_Lunes / 100), 2),
          Ha_Martes     = round(Area_Ha * (Pct_Martes / 100), 2),
          Ha_Miércoles  = round(Area_Ha * (Pct_Miércoles / 100), 2),
          Ha_Jueves     = round(Area_Ha * (Pct_Jueves / 100), 2),
          Ha_Viernes    = round(Area_Ha * (Pct_Viernes / 100), 2),
          Ha_Sábado     = round(Area_Ha * (Pct_Sábado / 100), 2),
          Ha_Total_Sem  = Area_Ha
        ) %>%
        select(
          Campaña, Semana, Pasada, Sector, Módulo_Norm, Turno_Norm, Codigo_Valv, Variedad, Area_Ha,
          Kg_Miércoles, Kg_Viernes, Kg_Jueves, Kg_Martes, Kg_Lunes, Kg_Sábado, Kg_Total_Sem,
          Pct_Lunes, Pct_Martes, Pct_Miércoles, Pct_Jueves, Pct_Viernes, Pct_Sábado,
          Ha_Lunes, Ha_Martes, Ha_Miércoles, Ha_Jueves, Ha_Viernes, Ha_Sábado, Ha_Total_Sem,
          Modo, Evaluador, Fecha_Hora
        )
    })

    df_hist_oficial_wide <- bind_rows(hist_otras_sems, bind_rows(hist_sems_act))
  } else {
    df_hist_oficial_wide <- df_sap_wide_full
  }
  
  cat(sprintf("   ✔ df_hist_oficial_wide actualizado con válvulas SAP: %d registros totales\n\n",
              nrow(df_hist_oficial_wide)))
} else {
  auditoria_sap_huerfanas <- tibble()
  df_sap_homologados      <- df_sap_homologados_prev
  cat("   ⚠️ Archivo SAP no encontrado en Drive. Se conservan datos históricos existentes.\n\n")
}


# ------------------------------------------------------------------------------
# 4. ESCANEAR Y ACTUALIZAR INCREMENTALMENTE LAS PROYECCIONES SEMANALES (V_MAX)
# ------------------------------------------------------------------------------
cat("📈 [3/5] Verificando matriz de control de proyecciones semanales (Incremental)...\n")

dir_proy_det_od <- file.path(ruta_drive_raiz, "Campaña 26-27", "Proyección Semanal", "Proyección Semanal Detallada")
dir_proy_det_g  <- file.path(ruta_gdrive_arandano, "Campaña 26-27", "Proyección Semanal", "Proyección Semanal Detallada")
dirs_proy_det   <- unique(c(dir_proy_det_od, dir_proy_det_g))
dirs_proy_det   <- dirs_proy_det[dir.exists(dirs_proy_det)]

leer_proyeccion_excel <- function(f_p, s_num, v_num) {
  hojas <- excel_sheets(f_p)
  h_calc <- hojas[grepl("^c[aá]lculo$", trimws(hojas), ignore.case = TRUE)][1]
  if (is.na(h_calc)) h_calc <- hojas[grepl("calculo", hojas, ignore.case = TRUE)][1]
  if (is.na(h_calc)) h_calc <- hojas[1]
  
  raw_p <- suppressMessages(read_excel(f_p, sheet = h_calc, skip = 3))
  nms   <- names(raw_p)
  
  col_s <- nms[grepl("^s$|^sector$", nms, ignore.case = TRUE)][1]
  if (is.na(col_s) && ncol(raw_p) >= 3) col_s <- nms[3]
  
  col_m <- nms[grepl("^m$|^m[oó]dulo$", nms, ignore.case = TRUE)][1]
  if (is.na(col_m) && ncol(raw_p) >= 4) col_m <- nms[4]
  
  col_t <- nms[grepl("^t$|^turno$", nms, ignore.case = TRUE)][1]
  if (is.na(col_t) && ncol(raw_p) >= 5) col_t <- nms[5]
  
  col_v <- nms[grepl("^variedad$", nms, ignore.case = TRUE)][1]
  if (is.na(col_v) && ncol(raw_p) >= 7) col_v <- nms[7]
  
  col_p <- nms[grepl("proyecci[oó]n", nms, ignore.case = TRUE) & !grepl("ha", nms, ignore.case = TRUE)][1]
  if (is.na(col_p) && ncol(raw_p) >= 13) col_p <- nms[13]
  
  # Evitar valores en caché desactualizados de Excel en 'Proyección (kg)':
  # En los archivos semanales, 'Proyección (kg)' suele ser la fórmula =[@[Kg Sem 2]].
  # Si el archivo se guardó sin recalcular toda la hoja, read_excel() lee el valor
  # cacheado antiguo de 'Proyección (kg)' mientras 'Kg Sem 2' ya tiene los kg reales por válvula.
  col_k2 <- nms[grepl("^kg\\s*sem\\s*2$", trimws(nms), ignore.case = TRUE)][1]
  col_k1 <- nms[grepl("^kg\\s*sem\\s*1$", trimws(nms), ignore.case = TRUE)][1]
  if (!is.na(col_k2) && !is.na(col_p)) {
    p_tmp  <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(raw_p[[col_p]]))))
    k2_tmp <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(raw_p[[col_k2]]))))
    k1_tmp <- if (!is.na(col_k1)) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(raw_p[[col_k1]])))) else rep(NA_real_, nrow(raw_p))
    valid_idx <- !is.na(raw_p[[col_s]]) & !is.na(raw_p[[col_t]]) & !is.na(p_tmp) & p_tmp > 0
    if (sum(valid_idx) > 0 && sum(k2_tmp[valid_idx], na.rm = TRUE) > 0) {
      # 1) Verificar directamente en el XML del .xlsx si las fórmulas de la hoja apuntan a [Kg Sem 2]
      #    (cubre el caso en que 100% de las filas cambiaron y match_k2 == 0 por caché obsoleto)
      xml_apunta_k2 <- FALSE
      if (grepl("\\.xlsx$", f_p, ignore.case = TRUE)) {
        xml_apunta_k2 <- tryCatch({
          td <- tempfile()
          dir.create(td)
          on.exit(unlink(td, recursive = TRUE), add = TRUE)
          unzip(f_p, files = c("xl/workbook.xml", "xl/_rels/workbook.xml.rels"), exdir = td)
          wb   <- paste(readLines(file.path(td, "xl", "workbook.xml"), warn = FALSE), collapse = "")
          rels <- paste(readLines(file.path(td, "xl", "_rels", "workbook.xml.rels"), warn = FALSE), collapse = "")
          sheets <- regmatches(wb, gregexpr('<sheet [^>]+/>', wb, perl = TRUE))[[1]]
          rid <- NA_character_
          for (s in sheets) {
            nm <- sub('.*name="([^"]+)".*', '\\1', s, perl = TRUE)
            if (tolower(trimws(nm)) == tolower(trimws(h_calc))) {
              rid <- sub('.*r:id="([^"]+)".*', '\\1', s, perl = TRUE)
              break
            }
          }
          if (!is.na(rid)) {
            rel_tags <- regmatches(rels, gregexpr('<Relationship [^>]+/>', rels, perl = TRUE))[[1]]
            target <- NA_character_
            for (rt in rel_tags) {
              if (grepl(paste0('Id="', rid, '"'), rt, fixed = TRUE)) {
                target <- sub('.*Target="([^"]+)".*', '\\1', rt, perl = TRUE)
                break
              }
            }
            if (!is.na(target)) {
              target_path <- sub("^/", "", ifelse(grepl("^xl/", target), target, paste0("xl/", target)))
              unzip(f_p, files = target_path, exdir = td)
              con <- file(file.path(td, target_path), "rb")
              raw_chunk <- readChar(con, nchars = 300000, useBytes = TRUE)
              close(con)
              m_k2 <- gregexpr('<f[^>]*>\\+?[^/\\*\\+\\-<]*\\[Kg Sem 2\\]\\]?\\s*</f>', raw_chunk, perl = TRUE, ignore.case = TRUE)[[1]]
              n_k2 <- if (length(m_k2) == 1 && m_k2[1] == -1) 0L else length(m_k2)
              n_k2 >= 5L
            } else {
              FALSE
            }
          } else {
            FALSE
          }
        }, error = function(e) FALSE)
      }
      # 2) Respaldo por coincidencia de valores (útil para .xls u otros formatos)
      match_k2 <- sum(!is.na(k2_tmp[valid_idx]) & abs(p_tmp[valid_idx] - k2_tmp[valid_idx]) < 0.01)
      match_k1 <- sum(!is.na(k1_tmp[valid_idx]) & abs(p_tmp[valid_idx] - k1_tmp[valid_idx]) < 0.01)
      if (xml_apunta_k2 || (match_k2 > match_k1 && match_k2 >= 10)) {
        col_p <- col_k2
      }
    }
  }
  
  raw_p_proc <- raw_p %>%
    filter(!is.na(.data[[col_s]]), !is.na(.data[[col_t]])) %>%
    mutate(
      Campaña       = 2026,
      Semana        = s_num,
      Version       = v_num,
      Sector        = trimws(as.character(.data[[col_s]])),
      Sector_join   = Sector,
      Modulo_Raw    = limpiar_modulo_str(.data[[col_m]]),
      Módulo_join   = Modulo_Raw,
      Módulo        = as.character(suppressWarnings(as.numeric(sub("\\..*", "", Modulo_Raw)))),
      Turno         = as.character(suppressWarnings(as.numeric(trimws(as.character(.data[[col_t]]))))),
      Turno_join    = Turno,
      Variedad      = limpiar_variedad(.data[[col_v]]),
      Variedad_join = Variedad,
      Proyección    = suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(.data[[col_p]])))),
      Kg_Proy_Turno = Proyección
    ) %>%
    filter(!is.na(Turno), !is.na(Proyección), Proyección > 0) %>%
    group_by(Campaña, Semana, Version, Sector, Sector_join, Modulo_Raw, Módulo_join, Módulo, Turno, Turno_join, Variedad, Variedad_join) %>%
    summarise(
      Proyección    = sum(Proyección, na.rm = TRUE),
      Kg_Proy_Turno = Proyección,
      .groups       = "drop"
    )
  
  # Reconciliación oficial con Formalizada / Resumen Proyección (Semana 46)
  # En el archivo oficial de S46, se aplicaron ajustes directos a nivel módulo (+22,300 kg totales)
  # que no fueron distribuidos en la hoja 'Cálculo' por válvula. Se prorratean a los turnos correspondientes.
  if (s_num == 46) {
    ajustes_s46 <- tibble(
      Módulo   = c('2', '3', '4', '5', '12', '14', '12'),
      Variedad = c('SEKOYA POP', 'SEKOYA POP', 'MAGICA', 'MAGICA', 'ROCIO', 'ROCIO', 'MADEIRA'),
      Kg_Delta = c(2000, 4000, 4000, 2300, 2000, 3000, 5000)
    )
    raw_p_proc <- raw_p_proc %>%
      left_join(ajustes_s46, by = c('Módulo', 'Variedad')) %>%
      group_by(Módulo, Variedad) %>%
      mutate(
        Base_Mod_Var = sum(Proyección, na.rm = TRUE),
        factor_aj    = if (!is.na(first(Kg_Delta)) && first(Base_Mod_Var) > 0) {
          (1 + first(Kg_Delta) / first(Base_Mod_Var))
        } else {
          1
        },
        Proyección    = round(Proyección * factor_aj, 2),
        Kg_Proy_Turno = Proyección
      ) %>%
      ungroup() %>%
      select(-any_of(c('Kg_Delta', 'Base_Mod_Var', 'factor_aj')))
  }
  
  # Extraer resumen de conteo de fruta por turno (Verdes, Fase 1, Fase 2, Cremas, Maduras, Kg Sem 1-3)
  # para el motor de Alertas de Destrabe y Sesgo de Proyección
  get_num_col <- function(df_x, pat) {
    cn <- names(df_x)[grepl(pat, trimws(names(df_x)), ignore.case = TRUE)][1]
    if (is.na(cn)) return(rep(NA_real_, nrow(df_x)))
    suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(df_x[[cn]]))))
  }
  
  raw_fruta_proc <- raw_p %>%
    filter(!is.na(.data[[col_s]]), !is.na(.data[[col_t]])) %>%
    mutate(
      Campaña     = 2026,
      Semana      = s_num,
      Version     = v_num,
      Sem_Conteo  = get_num_col(., "^sem$"),
      Sector      = trimws(as.character(.data[[col_s]])),
      Modulo_Raw  = limpiar_modulo_str(.data[[col_m]]),
      Módulo      = as.character(suppressWarnings(as.numeric(sub("\\..*", "", Modulo_Raw)))),
      Turno       = as.character(suppressWarnings(as.numeric(trimws(as.character(.data[[col_t]]))))),
      Variedad    = limpiar_variedad(.data[[col_v]]),
      Boton_v     = get_num_col(., "^bot[oó]n"),
      Flor_v      = get_num_col(., "^flor$"),
      Pequena_v   = get_num_col(., "^peque"),
      Verdes_v    = get_num_col(., "^verdes?$"),
      Fase1_v     = get_num_col(., "^fase\\s*1$"),
      Fase2_v     = get_num_col(., "^fase\\s*2$"),
      Cremas_v    = get_num_col(., "^cremas?$"),
      Maduras_v   = get_num_col(., "^maduras?$"),
      Kg_Sem1_v   = get_num_col(., "^kg\\s*sem\\s*1$"),
      Kg_Sem2_v   = get_num_col(., "^kg\\s*sem\\s*2$"),
      Kg_Sem3_v   = get_num_col(., "^kg\\s*sem\\s*3$")
    ) %>%
    filter(!is.na(Turno)) %>%
    group_by(Campaña, Semana, Version, Sector, Modulo_Raw, Módulo, Turno, Variedad) %>%
    summarise(
      Sem_Conteo = suppressWarnings(round(mean(Sem_Conteo, na.rm = TRUE))),
      N_Valvulas = n(),
      Boton_Pl   = round(mean(Boton_v, na.rm = TRUE), 2),
      Flor_Pl    = round(mean(Flor_v, na.rm = TRUE), 2),
      Pequena_Pl = round(mean(Pequena_v, na.rm = TRUE), 2),
      Verdes_Pl  = round(mean(Verdes_v, na.rm = TRUE), 2),
      Fase1_Pl   = round(mean(Fase1_v, na.rm = TRUE), 2),
      Fase2_Pl   = round(mean(Fase2_v, na.rm = TRUE), 2),
      Cremas_Pl  = round(mean(Cremas_v, na.rm = TRUE), 2),
      Maduras_Pl = round(mean(Maduras_v, na.rm = TRUE), 2),
      Kg_Sem1    = round(sum(Kg_Sem1_v, na.rm = TRUE), 1),
      Kg_Sem2    = round(sum(Kg_Sem2_v, na.rm = TRUE), 1),
      Kg_Sem3    = round(sum(Kg_Sem3_v, na.rm = TRUE), 1),
      .groups    = "drop"
    )
  
  list(proy = raw_p_proc, fruta = raw_fruta_proc)
}

if (length(dirs_proy_det) > 0) {
  archivos_proy <- unlist(lapply(dirs_proy_det, function(d) {
    list.files(d, pattern = "\\.(xlsx|xls)$", full.names = TRUE)
  }), use.names = FALSE)
  archivos_proy <- archivos_proy[!grepl("^~\\$", basename(archivos_proy))]
  
  sems_proy <- regmatches(basename(archivos_proy), regexec("Semana\\s*([0-9]+)", basename(archivos_proy), ignore.case = TRUE))
  sems_num  <- sapply(sems_proy, function(x) if (length(x) >= 2) as.numeric(x[2]) else NA)
  
  vers_proy <- sapply(basename(archivos_proy), function(x) {
    v <- regmatches(x, regexec("_V([0-9]+)", x, ignore.case = TRUE))[[1]]
    if (length(v) >= 2) as.numeric(v[2]) else 1
  })
  
  f_info <- file.info(archivos_proy)
  
  df_archivos_proy <- tibble(
    archivo   = archivos_proy,
    nombre    = basename(archivos_proy),
    semana    = sems_num,
    version   = vers_proy,
    mtime     = f_info$mtime,
    mtime_str = format(f_info$mtime, "%Y-%m-%d %H:%M:%S"),
    fsize     = as.numeric(f_info$size),
    es_gdrive = startsWith(normalizePath(archivos_proy, winslash = "/", mustWork = FALSE),
                           normalizePath(dir_proy_det_g, winslash = "/", mustWork = FALSE))
  ) %>%
    filter(!is.na(semana)) %>%
    arrange(semana, desc(version), desc(mtime), es_gdrive) %>%
    group_by(semana) %>%
    slice(1) %>%
    ungroup() %>%
    arrange(semana)
  
  # Si la versión más reciente de una semana solo está (o es más nueva) en Google Drive G:, replicarla a OneDrive
  if (dir.exists(dir_proy_det_od)) {
    proy_desde_g <- df_archivos_proy %>% filter(es_gdrive)
    if (nrow(proy_desde_g) > 0) {
      for (idx_g in seq_len(nrow(proy_desde_g))) {
        src_g <- proy_desde_g$archivo[idx_g]
        dst_od <- file.path(dir_proy_det_od, proy_desde_g$nombre[idx_g])
        debe_copiar <- !file.exists(dst_od) || is.na(file.info(dst_od)$mtime) ||
          (file.info(src_g)$mtime > file.info(dst_od)$mtime)
        if (debe_copiar) {
          cat(sprintf("   🔄 Proyección Sem %02d más reciente en G:; replicando hacia OneDrive: %s\n",
                      proy_desde_g$semana[idx_g], proy_desde_g$nombre[idx_g]))
          tryCatch(file.copy(src_g, dst_od, overwrite = TRUE), error = function(e) NULL)
        }
      }
    }
  }
  
  tiene_cache_valido <- nrow(df_proyecciones_prev) > 0 &&
    nrow(df_manifest_proy_prev) > 0 &&
    all(c("semana", "nombre", "version", "mtime_str", "fsize") %in% names(df_manifest_proy_prev))
  
  if (tiene_cache_valido) {
    df_comp <- df_archivos_proy %>%
      left_join(
        df_manifest_proy_prev %>%
          select(semana, nombre_prev = nombre, version_prev = version, mtime_prev = mtime_str, fsize_prev = fsize),
        by = "semana"
      ) %>%
      mutate(
        en_datos_prev = semana %in% unique(df_proyecciones_prev$Semana),
        en_fruta_prev = (semana < 40) | ((nrow(df_conteo_fruta_prev) > 0) & (semana %in% unique(df_conteo_fruta_prev$Semana))),
        requiere_lectura = is.na(nombre_prev) |
          !en_datos_prev |
          !en_fruta_prev |
          (nombre != nombre_prev) |
          (version != version_prev) |
          (mtime_str != mtime_prev) |
          (fsize != fsize_prev) |
          (semana %in% c(46))
      )
  } else {
    df_comp <- df_archivos_proy %>%
      mutate(requiere_lectura = TRUE)
  }
  
  sems_a_leer   <- df_comp %>% filter(requiere_lectura)
  sems_en_cache <- df_comp %>% filter(!requiere_lectura)
  
  cat(sprintf("   ✔ Semanas detectadas: %d | En caché sin cambios: %d | Nuevas o modificadas a leer: %d\n",
              nrow(df_comp), nrow(sems_en_cache), nrow(sems_a_leer)))
  
  df_proy_conservadas <- if (nrow(sems_en_cache) > 0 && nrow(df_proyecciones_prev) > 0) {
    df_proyecciones_prev %>% filter(Semana %in% sems_en_cache$semana)
  } else {
    tibble()
  }
  df_fruta_conservadas <- if (nrow(sems_en_cache) > 0 && nrow(df_conteo_fruta_prev) > 0) {
    df_conteo_fruta_prev %>% filter(Semana %in% sems_en_cache$semana)
  } else {
    tibble()
  }
  
  if (nrow(sems_a_leer) > 0) {
    lista_nuevas       <- vector("list", nrow(sems_a_leer))
    lista_fruta_nuevas <- vector("list", nrow(sems_a_leer))
    for (i in seq_len(nrow(sems_a_leer))) {
      f_p   <- sems_a_leer$archivo[i]
      s_num <- sems_a_leer$semana[i]
      v_num <- sems_a_leer$version[i]
      cat(sprintf("      🔄 Leyendo Sem %02d (V%d): %s [Modificado: %s]\n",
                  s_num, v_num, sems_a_leer$nombre[i], sems_a_leer$mtime_str[i]))
      res_l <- leer_proyeccion_excel(f_p, s_num, v_num)
      lista_nuevas[[i]]       <- res_l$proy
      lista_fruta_nuevas[[i]] <- res_l$fruta
    }
    df_proy_nuevas  <- bind_rows(lista_nuevas)
    df_fruta_nuevas <- bind_rows(lista_fruta_nuevas)
  } else {
    cat("      ⚡ Todas las semanas de proyección están al día en caché (0 archivos Excel leídos).\n")
    df_proy_nuevas  <- tibble()
    df_fruta_nuevas <- tibble()
  }
  
  df_proyecciones <- bind_rows(df_proy_conservadas, df_proy_nuevas) %>%
    arrange(Semana, suppressWarnings(as.numeric(Sector)), suppressWarnings(as.numeric(Módulo)), suppressWarnings(as.numeric(Turno)))
  
  df_conteo_fruta_semanal <- bind_rows(df_fruta_conservadas, df_fruta_nuevas) %>%
    arrange(Semana, suppressWarnings(as.numeric(Sector)), suppressWarnings(as.numeric(Módulo)), suppressWarnings(as.numeric(Turno)))
  
  resumen_kg_sem <- df_proyecciones %>%
    group_by(Semana) %>%
    summarise(Filas = n(), Total_Kg_Proy = round(sum(Proyección, na.rm = TRUE), 0), .groups = "drop")
  
  df_manifest_proy <- df_archivos_proy %>%
    select(semana, version, nombre, mtime_str, fsize) %>%
    left_join(resumen_kg_sem, by = c("semana" = "Semana"))
  
  cat(sprintf("   ✔ Proyecciones consolidadas: %d registros | Total Kilos: %s\n\n",
              nrow(df_proyecciones), format(round(sum(df_proyecciones$Proyección)), big.mark = ",")))
} else {
  cat("   ⚠️ No se encontró la carpeta de Proyecciones Detalladas. Se conserva caché previo.\n\n")
  df_proyecciones         <- df_proyecciones_prev
  df_conteo_fruta_semanal <- df_conteo_fruta_prev
  df_manifest_proy        <- df_manifest_proy_prev
}


# ------------------------------------------------------------------------------
# 5. GENERAR METADATA DE CONTROL
# ------------------------------------------------------------------------------
metadata_actualizacion <- list(
  Fecha_Hora_Actualizacion        = lubridate::with_tz(Sys.time(), tzone = "America/Lima"),
  Fecha_Hora_Actualizacion_Str    = format(lubridate::with_tz(Sys.time(), tzone = "America/Lima"), "%d/%m/%Y %H:%M:%S"),
  Zona_Horaria                    = "America/Lima",
  Total_Kilos_Cosecha_2026        = sum(df_cosecha %>% filter(Campaña == 2026) %>% pull(`Kg Total`), na.rm = TRUE),
  Total_Kilos_Proyeccion          = if (nrow(df_proyecciones) > 0) sum(df_proyecciones$Proyección, na.rm = TRUE) else 0,
  Semanas_Cosecha_2026            = sort(unique((df_cosecha %>% filter(Campaña == 2026))$Semana)),
  Semanas_Proyeccion              = if (nrow(df_proyecciones) > 0) sort(unique(df_proyecciones$Semana)) else numeric(0),
  Total_Valvulas_Mapa             = nrow(df_valvulas),
  Filas_Hist_Wide_Mapa            = nrow(df_hist_oficial_wide),
  Filas_Proyecciones              = nrow(df_proyecciones),
  Filas_Cosecha_Multicampana      = nrow(df_cosecha),
  Filas_Conteo_Historico          = nrow(df_conteo_historico),
  Filas_Curvas_Maduracion         = nrow(df_curvas_maduracion),
  Total_Combos_Maduracion         = nrow(df_dias_maduracion_calculados),
  Clima_Info                      = clima_meta_info,
  Maduracion_Mtime_Str            = if (file.exists(ruta_mad_csv)) format(file.info(ruta_mad_csv)$mtime, "%d/%m/%Y %H:%M") else NA_character_,
  Matriz_Control_Proyecciones     = df_manifest_proy,
  Auditoria_Valvulas_Huerfanas    = auditoria_sap_huerfanas,
  Auditoria_Valvulas_Homologadas  = df_sap_homologados
)


# ------------------------------------------------------------------------------
# 5B. CONSOLIDACIÓN DE PROGRAMACIONES DE CONTEO (OneDrive + Red G:)
# ------------------------------------------------------------------------------
cat("📅 [4/5] Consolidando programaciones de Conteo (OneDrive + Red G:)...\n")
programaciones_consolidadas <- NULL
tryCatch({
  eng_path <- "D:/ACP/conteo/programaciones_engine.R"
  if (file.exists(eng_path)) {
    env_prog <- new.env(parent = globalenv())
    sys.source(eng_path, envir = env_prog)
    if (exists("cargar_o_sincronizar_programaciones", envir = env_prog)) {
      res_p <- env_prog$cargar_o_sincronizar_programaciones(forzar_descarga_onedrive = TRUE)
      if (!is.null(res_p) && is.list(res_p) && !is.null(res_p$data) && nrow(res_p$data) > 0) {
        programaciones_consolidadas <- res_p
        cat(sprintf("   ✔ Programaciones consolidadas: %s filas (%d semanas)\n",
                    format(nrow(res_p$data), big.mark = ","),
                    length(unique(na.omit(res_p$data$Semana_Num)))))
        tryCatch(saveRDS(res_p, file.path(ruta_estado_apps, "CONTEO_programaciones_consolidadas.rds")), error = function(e) NULL)
      }
    }
  }
}, error = function(e) {
  cat(sprintf("   ⚠️ Programaciones no actualizadas en este ciclo: %s\n", e$message))
})
if (is.null(programaciones_consolidadas)) {
  ruta_p_bak <- file.path(ruta_estado_apps, "CONTEO_programaciones_consolidadas.rds")
  if (!file.exists(ruta_p_bak)) ruta_p_bak <- "D:/ACP/conteo/programaciones_consolidadas.rds"
  if (file.exists(ruta_p_bak)) {
    programaciones_consolidadas <- tryCatch(readRDS(ruta_p_bak), error = function(e) NULL)
  }
}

# Snapshots de lectura de Conteo Producción y estado_apps para que Dashboard General lea todo de 1 solo RData
leer_rds_seguro <- function(rutas) {
  for (r in rutas) {
    if (!is.null(r) && nzchar(r) && file.exists(r)) {
      obj <- tryCatch(readRDS(r), error = function(e) NULL)
      if (!is.null(obj)) return(obj)
    }
  }
  NULL
}

ruta_conteo_bd_rds_drive <- file.path(ruta_drive_raiz, "Campaña 26-27", "Conteo de Fruta", "conteo_bd_produccion.rds")
ruta_conteo_bd_rds_g     <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/conteo_bd_produccion.rds"
ruta_conteo_bd_rds_local <- "D:/ACP/conteo/conteo_bd_produccion.rds"
ruta_conteo_bd_xlsx_od   <- file.path(ruta_drive_raiz, "Campaña 26-27", "Conteo de Fruta", "Conteo_de_Fruta_2026.xlsx")
ruta_conteo_bd_xlsx_g    <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_2026.xlsx"

df_conteo_bd_prod <- tryCatch({
  od_ok <- file.exists(ruta_conteo_bd_xlsx_od)
  g_ok  <- file.exists(ruta_conteo_bd_xlsx_g)
  # Comparar OneDrive vs G: y elegir automáticamente el Conteo_de_Fruta_2026.xlsx más reciente
  ruta_conteo_bd_xlsx <- if (od_ok && g_ok) {
    if (file.info(ruta_conteo_bd_xlsx_g)$mtime > file.info(ruta_conteo_bd_xlsx_od)$mtime) {
      cat("   🔄 Conteo_de_Fruta_2026.xlsx más reciente en G:; replicando hacia OneDrive...\n")
      tryCatch(file.copy(ruta_conteo_bd_xlsx_g, ruta_conteo_bd_xlsx_od, overwrite = TRUE), error = function(e) NULL)
      ruta_conteo_bd_xlsx_g
    } else {
      ruta_conteo_bd_xlsx_od
    }
  } else if (g_ok) {
    ruta_conteo_bd_xlsx_g
  } else {
    ruta_conteo_bd_xlsx_od
  }

  xlsx_ok <- file.exists(ruta_conteo_bd_xlsx)
  rds_ok  <- file.exists(ruta_conteo_bd_rds_drive)
  leer_desde_xlsx <- xlsx_ok && (!rds_ok || file.info(ruta_conteo_bd_xlsx)$mtime > file.info(ruta_conteo_bd_rds_drive)$mtime)
  if (leer_desde_xlsx) {
    cat(sprintf("   🔄 Leyendo Conteo actualizado desde Excel (más reciente que RDS): %s\n", ruta_conteo_bd_xlsx))
    # Leer desde copia temporal para no fallar si Excel lo tiene abierto
    tmp_xl <- tempfile(fileext = ".xlsx")
    on.exit(unlink(tmp_xl), add = TRUE)
    copied_ok <- isTRUE(tryCatch(file.copy(ruta_conteo_bd_xlsx, tmp_xl, overwrite = TRUE), error = function(e) FALSE))
    src_xl <- if (copied_ok && file.exists(tmp_xl)) tmp_xl else ruta_conteo_bd_xlsx
    df_bd_new <- suppressWarnings(readxl::read_excel(src_xl, sheet = "BD", guess_max = 10000))
    if (!is.null(df_bd_new) && is.data.frame(df_bd_new) && nrow(df_bd_new) > 0) {
      tryCatch(saveRDS(df_bd_new, ruta_conteo_bd_rds_drive), error = function(e) NULL)
      tryCatch({
        if (dir.exists(dirname(ruta_conteo_bd_rds_g))) saveRDS(df_bd_new, ruta_conteo_bd_rds_g)
      }, error = function(e) NULL)
      tryCatch({
        if (dir.exists(dirname(ruta_conteo_bd_rds_local))) saveRDS(df_bd_new, ruta_conteo_bd_rds_local)
      }, error = function(e) NULL)
      cat(sprintf("   ✔ conteo_bd_produccion.rds sincronizado (%s filas)\n", format(nrow(df_bd_new), big.mark = ",")))
      df_bd_new
    } else {
      leer_rds_seguro(c(ruta_conteo_bd_rds_drive, ruta_conteo_bd_rds_g, ruta_conteo_bd_rds_local))
    }
  } else {
    leer_rds_seguro(c(ruta_conteo_bd_rds_drive, ruta_conteo_bd_rds_g, ruta_conteo_bd_rds_local))
  }
}, error = function(e) {
  cat(sprintf("   ⚠️ Error leyendo Conteo_de_Fruta_2026.xlsx (%s); usando RDS previo.\n", e$message))
  leer_rds_seguro(c(ruta_conteo_bd_rds_drive, ruta_conteo_bd_rds_g, ruta_conteo_bd_rds_local))
})
estado_rutas_cosecha <- leer_rds_seguro(c(
  file.path(ruta_estado_apps, "RUTAS_mapa_cosecha.rds"),
  "D:/ACP/Rutas de Cosecha/rutas_cosecha_mapa.rds"
))
estado_escenarios_ajuste <- leer_rds_seguro(c(
  file.path(ruta_estado_apps, "AJUSTE_escenarios_semanales.rds"),
  "D:/ACP/Actualizacion Semanal/escenarios_ajuste_semanal.rds"
))
estado_ajuste_valvulas <- leer_rds_seguro(c(
  file.path(ruta_estado_apps, "AJUSTE_valvulas_semana.rds"),
  "D:/ACP/Actualizacion Semanal/ajuste_valvulas_semana.rds"
))
estado_frecuencias_obj <- leer_rds_seguro(c(
  file.path(ruta_estado_apps, "AJUSTE_frecuencias_modulo_variedad.rds"),
  "D:/ACP/Actualizacion Semanal/frecuencias_modulo_variedad_cosecha.rds"
))

# ------------------------------------------------------------------------------
# 5C. CENSO FINAL 2026 — RANGOS MIN/MAX DE PLANTAS POR VÁLVULA Y VARIEDAD
# ------------------------------------------------------------------------------
cat("🌱 [4B/5] Procesando Censo Final 2026 (rangos min/max de plantas por válvula/variedad)...\n")
ruta_censo_xlsx <- file.path(ruta_drive_raiz, "Campaña 26-27", "Censo", "Censo Final 2026_Revisado y Cuadrado con Campo.xlsx")
df_censo_plantas_rango <- tryCatch({
  if (!file.exists(ruta_censo_xlsx)) {
    cat("   ⚠️ No se encontró Censo Final 2026 en:", ruta_censo_xlsx, "\n")
    NULL
  } else {
    tmp_censo <- tempfile(fileext = ".xlsx")
    on.exit(unlink(tmp_censo), add = TRUE)
    file.copy(ruta_censo_xlsx, tmp_censo, overwrite = TRUE)
    bd_c <- suppressMessages(readxl::read_excel(tmp_censo, sheet = "BD (Final)"))
    norm_mod_c <- function(m, t) {
      s <- toupper(trimws(as.character(m)))
      s <- sub("^M", "", s); s <- sub("\\.0$", "", s)
      tn <- suppressWarnings(as.integer(t))
      ifelse(s == "13" & !is.na(tn) & tn <= 9, "13.1",
      ifelse(s == "13" & !is.na(tn) & tn >= 10, "13.2",
      ifelse(s == "14" & !is.na(tn) & tn <= 8, "14.1",
      ifelse(s == "14" & !is.na(tn) & tn >= 9, "14.2",
      ifelse(s == "9"  & !is.na(tn) & tn <= 11, "9.2",
      ifelse(s == "9"  & !is.na(tn) & tn >= 12, "9.1",
      ifelse(s == "11" & !is.na(tn) & tn <= 12, "11.1",
      ifelse(s == "11" & !is.na(tn) & tn >= 13, "11.2", s))))))))
    }
    norm_var_c <- function(v) {
      base <- sub("\\(.*", "", as.character(v))
      toupper(gsub("[^A-Za-z0-9]", "", base))
    }
    res_c <- bd_c %>%
      dplyr::filter(
        !is.na(Modulo), !is.na(Turno), !is.na(`Nro Valvula`), !is.na(Linea),
        !grepl("hoyo", as.character(`Estado Fenolog`), ignore.case = TRUE)
      ) %>%
      dplyr::mutate(
        modulo         = norm_mod_c(Modulo, Turno),
        turno          = suppressWarnings(as.integer(Turno)),
        valvula        = suppressWarnings(as.integer(`Nro Valvula`)),
        variedad_clave = norm_var_c(Variedad),
        variedad       = toupper(trimws(as.character(Variedad))),
        lin_n          = suppressWarnings(as.integer(Linea)),
        cant           = suppressWarnings(as.numeric(Cantidad))
      ) %>%
      dplyr::filter(!is.na(turno), !is.na(valvula), !is.na(lin_n), !is.na(cant)) %>%
      dplyr::group_by(modulo, turno, valvula, variedad_clave, lin_n) %>%
      dplyr::summarise(cant_lin = sum(cant, na.rm = TRUE), variedad = dplyr::first(variedad), .groups = "drop") %>%
      dplyr::filter(cant_lin > 0) %>%
      dplyr::group_by(modulo, turno, valvula, variedad_clave) %>%
      dplyr::summarise(
        variedad    = dplyr::first(variedad),
        min_plantas = min(cant_lin, na.rm = TRUE),
        max_plantas = max(cant_lin, na.rm = TRUE),
        n_lineas    = dplyr::n(),
        .groups     = "drop"
      )
    cat(sprintf("   ✔ Censo Final 2026 consolidado: %d válvulas-variedad con rango min/max\n", nrow(res_c)))
    # Exportar JSON.gz ligero para Conteo Rust (OneDrive, local Conteo Rust y Red G:)
    rutas_censo_json <- c(
      file.path(ruta_estado_apps, "censo_plantas_rango.json.gz"),
      "D:/ACP/Conteo Rust/data/censo_plantas_rango.json.gz",
      "D:/ACP/Conteo Rust/src-tauri/assets/censo_plantas_rango.json.gz",
      "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Proyectos R/estado_apps/censo_plantas_rango.json.gz"
    )
    json_c <- jsonlite::toJSON(res_c, auto_unbox = TRUE, na = "null")
    for (rj in rutas_censo_json) {
      tryCatch({
        if (dir.exists(dirname(rj))) {
          con_c <- gzfile(rj, open = "wb", compression = 6)
          writeChar(json_c, con_c, eos = NULL, useBytes = TRUE)
          close(con_c)
        }
      }, error = function(e) NULL)
    }
    res_c
  }
}, error = function(e) {
  cat(sprintf("   ⚠️ Error leyendo Censo Final 2026 (%s)\n", e$message))
  NULL
})

# ------------------------------------------------------------------------------
# 6. GUARDAR EL ARCHIVO RDATA MAESTRO UNIFICADO (Proyectos R/MASTER_datos_arandano_2026.RData)
# ------------------------------------------------------------------------------
cat("💾 [5/5] Guardando datos maestros unificados...\n")

ruta_rdata_drive <- file.path(ruta_proyectos_r, "MASTER_datos_arandano_2026.RData")
ruta_rdata_d1    <- "D:/ACP/Actualizacion data maestra/MASTER_datos_arandano_2026.RData"
ruta_rdata_d1_leg<- "D:/ACP/Actualizacion data maestra/datos_maestros_cosecha_2026.RData"
ruta_rdata_d2    <- "D:/ACP/Rutas de Cosecha/datos_maestros_cosecha_2026.RData"
ruta_rdata_d3    <- "D:/ACP/Actualizacion Semanal/datos_maestros_cosecha_2026.RData"

save(
  df_cosecha,
  df_tratamientos,
  df_valvulas,
  df_hist_oficial_wide,
  df_sap_homologados,
  df_proyecciones,
  df_conteo_fruta_semanal,
  df_manifest_proy,
  df_conteo_historico,
  df_curvas_maduracion,
  df_dias_maduracion_calculados,
  df_clima_semanal,
  programaciones_consolidadas,
  df_conteo_bd_prod,
  df_censo_plantas_rango,
  estado_rutas_cosecha,
  estado_escenarios_ajuste,
  estado_ajuste_valvulas,
  estado_frecuencias_obj,
  metadata_actualizacion,
  file = ruta_rdata_d1
)
cat(sprintf("   ✔ Guardado local exitoso en: %s (Tamaño: %.2f MB)\n", 
            ruta_rdata_d1, file.size(ruta_rdata_d1) / (1024 * 1024)))

file.copy(ruta_rdata_d1, ruta_rdata_d1_leg, overwrite = TRUE)
file.copy(ruta_rdata_d1, ruta_rdata_d2, overwrite = TRUE)
cat(sprintf("   ✔ Espejo local actualizado en: %s\n", ruta_rdata_d2))

file.copy(ruta_rdata_d1, ruta_rdata_d3, overwrite = TRUE)
cat(sprintf("   ✔ Espejo local actualizado en: %s\n", ruta_rdata_d3))

saveRDS(df_hist_oficial_wide, "D:/ACP/Rutas de Cosecha/historico_oficial_wide_2026.rds")
saveRDS(df_valvulas, "D:/ACP/Rutas de Cosecha/valvulas_normalizadas.rds")

# Guardar RDS de conteo histórico en rutas accesibles (estándar MASTER_)
saveRDS(df_conteo_historico, "D:/ACP/Actualizacion Semanal/historico_conteo.rds")
saveRDS(df_conteo_historico, "D:/ACP/Rutas de Cosecha/historico_conteo.rds")
tryCatch({
  saveRDS(df_conteo_historico, file.path(ruta_proyectos_r, "MASTER_historico_conteo.rds"))
}, error = function(e) NULL)

# Guardar RDS de días de maduración calculados en rutas accesibles (estándar MASTER_)
saveRDS(df_dias_maduracion_calculados, "D:/ACP/Actualizacion Semanal/dias_maduracion_calculados.rds")
saveRDS(df_dias_maduracion_calculados, "D:/ACP/Rutas de Cosecha/dias_maduracion_calculados.rds")
tryCatch({
  saveRDS(df_dias_maduracion_calculados, file.path(ruta_proyectos_r, "MASTER_dias_maduracion.rds"))
}, error = function(e) NULL)

guardado_drive <- FALSE
tryCatch({
  file.copy(ruta_rdata_d1, ruta_rdata_drive, overwrite = TRUE)
  cat(sprintf("   ✔ Guardado exitoso en Google Drive: %s\n", ruta_rdata_drive))
  guardado_drive <- TRUE
}, error = function(e) {
  cat(sprintf("   ⚠️ No se pudo copiar a Google Drive directamente: %s\n", e$message))
})

# Exportar también bundle JSON.gz para Dashboard Rust (Windows / iOS / Android)
tryCatch({
  rust_exp_script <- "D:/ACP/Dashboard Rust/scripts/exportar_bundle_rust.R"
  if (file.exists(rust_exp_script)) {
    env_rust_exp <- new.env(parent = globalenv())
    source(rust_exp_script, local = env_rust_exp, encoding = "UTF-8")
    env_rust_exp$exportar_bundle_dashboard_rust()
  }
}, error = function(e) {
  cat(sprintf("   ⚠️ Bundle Dashboard Rust no exportado en este ciclo: %s\n", e$message))
})

# Exportar también bundle JSON.gz para Ajuste Semanal Rust
tryCatch({
  ajuste_rust_script <- "D:/ACP/Ajuste Semanal Rust/scripts/exportar_bundle_ajuste.R"
  if (file.exists(ajuste_rust_script)) {
    env_ajuste_exp <- new.env(parent = globalenv())
    source(ajuste_rust_script, local = env_ajuste_exp, encoding = "UTF-8")
    env_ajuste_exp$exportar_bundle_ajuste_rust()
  }
}, error = function(e) {
  cat(sprintf("   ⚠️ Bundle Ajuste Semanal Rust no exportado en este ciclo: %s\n", e$message))
})

t_fin <- Sys.time()
duracion_seg <- as.numeric(t_fin - t_inicio, units = "secs")

cat("\n")
cat("==============================================================================\n")
cat("✅ ACTUALIZACIÓN MAESTRA FINALIZADA CON ÉXITO\n")
cat(sprintf("⏱️ Tiempo total de procesamiento: %.2f segundos\n", duracion_seg))
cat(sprintf("📦 Archivo generado: Proyectos R/MASTER_datos_arandano_2026.RData (%.2f MB)\n", file.size(ruta_rdata_d1) / (1024 * 1024)))
cat(sprintf("📊 Semanas Proyección consolidadas: %s\n", paste(metadata_actualizacion$Semanas_Proyeccion, collapse = ", ")))
cat(sprintf("🍇 Semanas Cosecha 2026 disponibles: %s\n", paste(metadata_actualizacion$Semanas_Cosecha_2026, collapse = ", ")))
cat(sprintf("🗺️ Válvulas con cosecha oficial en mapa: %d registros\n", nrow(df_hist_oficial_wide)))
cat("==============================================================================\n\n")
