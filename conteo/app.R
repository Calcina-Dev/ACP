# ==============================================================================
# PROYECTO: CONTEO DE FRUTA & AUDITORÍA DE PROGRAMACIÓN (SHINY)
# Agrícola Cerro Prieto (ACP) • Lineamientos Emil Kowalski & Diseño Moderno
#
# Pestañas Consolidadas:
#   1. Datos (Flores & Fases filtrados + Módulos 9.1, 9.2, etc. disgregados)
#   2. Fuera de Fecha (Regla ACP: Válvulas deben subirse el día programado a las 6:30 pm)
#   3. Faltante (Programado por día y no ejecutado / Incompleto)
#   4. Errores por Evaluador (Consolidado y ranking de incidencias por persona)
#   5. Programación & Trabajadores (Consolidado con asignación diaria por color)
# ==============================================================================

library(shiny)
library(readxl)
library(writexl)
library(DT)
library(dplyr)
library(tidyr)
library(htmltools)
library(lubridate)
library(tidyxl)
library(httr)
library(plotly)
library(jsonlite)

# Cargar motor de consolidación de programaciones y conteo histórico (ruta portable para shinyapps.io)
source(if (file.exists("programaciones_engine.R")) "programaciones_engine.R" else "d:/ACP/conteo/programaciones_engine.R")

# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------
# CATÁLOGO SATELITAL KMZ DE VÁLVULAS (WGS84 + NORMALIZACIÓN 9.1/9.2, 11.1/11.2, 13.1/13.2, 14.1/14.2)
# ------------------------------------------------------------------------------
normalizar_modulo_desagregado_kmz <- function(modulo, turno = NA) {
  mod_chr <- trimws(as.character(modulo))
  mod_chr <- sub("^M", "", toupper(mod_chr))
  mod_chr <- sub("\\.0+$", "", mod_chr)
  turno_num <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(turno))))
  dplyr::case_when(
    is.na(mod_chr) | mod_chr == "" ~ NA_character_,
    mod_chr == "9"  & !is.na(turno_num) & turno_num >= 1 & turno_num <= 11 ~ "9.2",
    mod_chr == "9"  & !is.na(turno_num) & turno_num >= 12                  ~ "9.1",
    mod_chr == "11" & !is.na(turno_num) & turno_num >= 1 & turno_num <= 12 ~ "11.1",
    mod_chr == "11" & !is.na(turno_num) & turno_num >= 13                  ~ "11.2",
    mod_chr == "13" & !is.na(turno_num) & turno_num >= 1 & turno_num <= 9  ~ "13.1",
    mod_chr == "13" & !is.na(turno_num) & turno_num >= 10                  ~ "13.2",
    mod_chr == "14" & !is.na(turno_num) & turno_num >= 1 & turno_num <= 8  ~ "14.1",
    mod_chr == "14" & !is.na(turno_num) & turno_num >= 9                   ~ "14.2",
    TRUE ~ mod_chr
  )
}

homologar_codigo_mapa_acp <- function(codigo_norm) {
  c_chr <- toupper(trimws(as.character(codigo_norm)))
  dplyr::case_when(
    c_chr == "M12-T8-V25"     ~ "M12-T5-V25",
    c_chr %in% c("M11.2-T21-V100", "M11.2-T23-V100", "M11-T21-V100", "M11-T23-V100") ~ "M11.2-T24-V100",
    c_chr %in% c("M11.2-T21-V101", "M11.2-T23-V101", "M11-T21-V101", "M11-T23-V101") ~ "M11.2-T24-V91",
    c_chr %in% c("M11.2-T21-V104", "M11-T21-V104")                                   ~ "M11.2-T24-V104",
    c_chr %in% c("M11.2-T23-V90", "M11-T23-V90")                                     ~ "M11.2-T24-V90",
    c_chr %in% c("M11.2-T23-V91", "M11-T23-V91")                                     ~ "M11.2-T24-V91",
    c_chr %in% c("M12-T17-V67", "M12-T18-V67")                                       ~ "M12-T19-V67",
    c_chr %in% c("M12-T17-V68", "M12-T18-V68")                                       ~ "M12-T19-V68",
    c_chr %in% c("M12-T17-V71", "M12-T18-V71")                                       ~ "M12-T20-V71",
    c_chr == "M11.2-T24-V102" ~ "M11.2-T24-V92",
    c_chr == "M11.2-T24-V101" ~ "M11.2-T24-V91",
    c_chr == "M11.2-T13-V93"  ~ "M11.2-T13-V82",
    c_chr == "M6-T6-V51"      ~ "M6-T6-V50",
    TRUE ~ c_chr
  )
}

cargar_catalogo_mapa_conteo <- function() {
  rutas_kmz <- c(
    "www/kmz_wgs84.geojson",
    "d:/ACP/conteo/www/kmz_wgs84.geojson",
    "d:/ACP/Dashboard General/www/kmz_wgs84.geojson"
  )
  for (rk in rutas_kmz) {
    if (file.exists(rk)) {
      gj <- tryCatch(jsonlite::fromJSON(rk, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(gj) && !is.null(gj$features) && length(gj$features) > 0) {
        rows <- lapply(gj$features, function(f) {
          p <- f$properties
          if (!isTRUE(p$es_valvula)) return(NULL)
          cn <- toupper(trimws(as.character(p$codigo_norm %||% "")))
          if (!nzchar(cn)) return(NULL)
          mod_s <- as.character(p$Modulo %||% "")
          tur_i <- suppressWarnings(as.integer(as.numeric(p$Turno %||% NA)))
          val_m <- sub("^.*-V([0-9]+)$", "\\1", cn)
          val_i <- suppressWarnings(as.integer(val_m))
          mod_sub <- normalizar_modulo_desagregado_kmz(mod_s, tur_i)
          mod_base <- sub("\\..*", "", mod_sub)
          tibble(
            id              = cn,
            idx             = as.integer(p$idx %||% NA_integer_),
            codigo          = cn,
            codigo_norm     = cn,
            Sector          = paste0("M", mod_sub),
            Módulo          = mod_sub,
            Módulo_Sub      = mod_sub,
            Modulo_Base     = mod_base,
            Turno           = tur_i,
            Turno_Int       = tur_i,
            Válvula         = val_i,
            Valv_Int        = val_i,
            Variedad        = as.character(p$Variedad %||% "SIN VARIEDAD"),
            Grupo           = as.character(p$Breeder %||% ""),
            Área            = suppressWarnings(as.numeric(p$Area_Ha %||% NA_real_)),
            codigo_base_mtv = paste0("M", mod_base, "-T", tur_i, "-V", val_i),
            codigo_sub_mv   = paste0("M", mod_sub, "-V", val_i),
            codigo_base_mv  = paste0("M", mod_base, "-V", val_i)
          )
        })
        df_kmz <- bind_rows(rows)
        if (nrow(df_kmz) > 0) return(df_kmz)
      }
    }
  }
  tibble()
}

df_valvulas_mapa_conteo <- cargar_catalogo_mapa_conteo()

# Tablas de lookup rápidas contra polígonos KMZ (exacto homologado -> M_base-T-V -> M_sub-V -> M_base-V)
lookup_mapa_exact <- if (nrow(df_valvulas_mapa_conteo) > 0) {
  d <- df_valvulas_mapa_conteo %>% distinct(codigo_norm, .keep_all = TRUE)
  setNames(d$id, d$codigo_norm)
} else character(0)

lookup_mapa_mtv <- if (nrow(df_valvulas_mapa_conteo) > 0) {
  d <- df_valvulas_mapa_conteo %>% distinct(codigo_base_mtv, .keep_all = TRUE)
  setNames(d$id, d$codigo_base_mtv)
} else character(0)

lookup_mapa_sub_mv <- if (nrow(df_valvulas_mapa_conteo) > 0) {
  d <- df_valvulas_mapa_conteo %>% distinct(codigo_sub_mv, .keep_all = TRUE)
  setNames(d$id, d$codigo_sub_mv)
} else character(0)

lookup_mapa_mv <- if (nrow(df_valvulas_mapa_conteo) > 0) {
  d <- df_valvulas_mapa_conteo %>% distinct(codigo_base_mv, .keep_all = TRUE)
  setNames(d$id, d$codigo_base_mv)
} else character(0)

resolver_id_mapa <- function(modulo, turno, valvula) {
  m_sub  <- normalizar_modulo_desagregado_kmz(modulo, turno)
  m_base <- sub("\\..*", "", coalesce(m_sub, ""))
  t_int  <- suppressWarnings(as.integer(as.numeric(as.character(turno))))
  v_int  <- suppressWarnings(as.integer(as.numeric(as.character(valvula))))
  k_ex   <- homologar_codigo_mapa_acp(paste0("M", m_sub, "-T", t_int, "-V", v_int))
  k_mtv  <- paste0("M", m_base, "-T", t_int, "-V", v_int)
  k_smv  <- paste0("M", m_sub, "-V", v_int)
  k_mv   <- paste0("M", m_base, "-V", v_int)
  id1    <- unname(lookup_mapa_exact[k_ex])
  id2    <- unname(lookup_mapa_mtv[k_mtv])
  id3    <- unname(lookup_mapa_sub_mv[k_smv])
  id4    <- unname(lookup_mapa_mv[k_mv])
  dplyr::coalesce(id1, id2, id3, id4)
}

# Límite de subida de archivos (hasta 100MB)
options(shiny.maxRequestSize = 100 * 1024^2)

# ------------------------------------------------------------------------------
# FUNCIONES AUXILIARES & CÓDIGO DE ACTUALIZACIÓN SEMANAL
# ------------------------------------------------------------------------------

formatear_tamano_archivo <- function(bytes) {
  if (is.null(bytes) || is.na(bytes) || bytes <= 0) return("0 KB")
  if (bytes < 1024) return(paste(bytes, "B"))
  if (bytes < 1024^2) return(paste0(round(bytes / 1024, 1), " KB"))
  return(paste0(round(bytes / 1024^2, 2), " MB"))
}

detectar_salto_encabezado <- function(path, sheet = 1) {
  tryCatch({
    preview <- suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE, n_max = 4))
    if (nrow(preview) == 0) return(0)
    
    r1_non_na <- sum(!is.na(preview[1, ]))
    r2_non_na <- if (nrow(preview) >= 2) sum(!is.na(preview[2, ])) else 0
    r3_non_na <- if (nrow(preview) >= 3) sum(!is.na(preview[3, ])) else 0
    
    if (r1_non_na <= 2 && r2_non_na >= 3) return(1)
    
    r1_text <- paste(as.character(preview[1, ]), collapse = " ")
    if (grepl("reporte|informe|conteo|resumen", r1_text, ignore.case = TRUE) && r2_non_na >= 3) return(1)
    if (r1_non_na <= 2 && r2_non_na <= 2 && r3_non_na >= 3) return(2)
    
    return(0)
  }, error = function(e) 0)
}

ordenar_modulos_natural <- function(mods) {
  mods <- unique(na.omit(as.character(mods)))
  if (length(mods) == 0) return(character(0))
  parts <- strsplit(mods, "\\.")
  main <- sapply(parts, function(p) suppressWarnings(as.numeric(p[1])))
  sub  <- sapply(parts, function(p) if (length(p) > 1) suppressWarnings(as.numeric(p[2])) else 0)
  mods[order(main, sub)]
}

extraer_solo_fecha <- function(x) {
  if (is.null(x) || length(x) == 0) return(as.Date(character(0)))
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) {
    num_x <- as.numeric(x)
    ok_num <- num_x[!is.na(num_x)]
    if (length(ok_num) > 0 && all(abs(ok_num %% 86400) < 1e-6)) {
      return(as.Date(x, tz = "UTC"))
    }
    tz_x <- attr(x, "tzone")
    if (is.null(tz_x) || !nzchar(tz_x[1]) || identical(tz_x[1], "UTC") || identical(tz_x[1], "GMT")) {
      return(as.Date(x, tz = "UTC"))
    }
    return(as.Date(x, tz = tz_x[1]))
  }
  if (is.numeric(x)) return(suppressWarnings(as.Date(x, origin = "1899-12-30")))
  txt <- trimws(as.character(x))
  d1 <- suppressWarnings(as.Date(substr(txt, 1, 10), format = "%d/%m/%Y"))
  d2 <- suppressWarnings(as.Date(substr(txt, 1, 10), format = "%Y-%m-%d"))
  d3 <- suppressWarnings(as.Date(lubridate::dmy(txt)))
  d4 <- suppressWarnings(as.Date(lubridate::ymd(txt)))
  dplyr::coalesce(d1, d2, d3, d4)
}

parsear_fecha_hora_subida <- function(x) {
  if (is.null(x) || length(x) == 0) return(as.POSIXct(character(0)))
  txt <- trimws(as.character(x))
  dt1 <- suppressWarnings(lubridate::dmy_hms(txt, tz = "America/Lima"))
  dt2 <- suppressWarnings(lubridate::ymd_hms(txt, tz = "America/Lima"))
  dt3 <- suppressWarnings(lubridate::dmy_hm(txt, tz = "America/Lima"))
  dt4 <- suppressWarnings(lubridate::ymd_hm(txt, tz = "America/Lima"))
  dplyr::coalesce(dt1, dt2, dt3, dt4)
}

map_dia_a_num <- function(dias) {
  if (is.null(dias) || length(dias) == 0) return(integer(0))
  dias_clean <- chartr("áéíóú", "aeiou", tolower(trimws(as.character(dias))))
  dplyr::case_when(
    grepl("^lun", dias_clean) ~ 1L,
    grepl("^mar", dias_clean) ~ 2L,
    grepl("^mie", dias_clean) ~ 3L,
    grepl("^jue", dias_clean) ~ 4L,
    grepl("^vie", dias_clean) ~ 5L,
    grepl("^sab", dias_clean) ~ 6L,
    grepl("^dom", dias_clean) ~ 7L,
    TRUE ~ NA_integer_
  )
}

obtener_texto_corte_auditoria <- function(sem_eval = NULL, sem_actual_ref = NULL) {
  ahora_lima <- lubridate::now(tzone = "America/Lima")
  hoy_lima <- as.Date(ahora_lima, tz = "America/Lima")
  sem_actual_lima <- if (!is.null(sem_actual_ref) && !is.na(sem_actual_ref)) as.integer(sem_actual_ref) else as.integer(lubridate::isoweek(hoy_lima))
  if (is.null(sem_eval)) {
    return("Consolidado histórico")
  }
  wday_hoy <- lubridate::wday(hoy_lima, week_start = 1)
  hora_min <- lubridate::hour(ahora_lima) * 60 + lubridate::minute(ahora_lima)
  es_pasada_530 <- hora_min >= (17 * 60 + 30)
  es_pasada_630 <- hora_min >= (18 * 60 + 30)
  
  if (sem_eval < sem_actual_lima) {
    return(paste0("Semana ", sem_eval, " histórica completa (Cerrada)"))
  }
  
  nombres_dias <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
  dia_actual_nombre <- if (wday_hoy >= 1 && wday_hoy <= 7) nombres_dias[wday_hoy] else "Hoy"
  
  if (es_pasada_630) {
    paste0("Auditando hasta hoy ", dia_actual_nombre, " (Cierre 5:30 PM / 6:30 PM completado)")
  } else if (es_pasada_530) {
    paste0("Auditando hoy ", dia_actual_nombre, " (Cerrado para Con Equipo 5:30 PM · Sin Equipo vence 6:30 PM)")
  } else {
    dia_ayer_nombre <- if (wday_hoy > 1) nombres_dias[wday_hoy - 1] else "Semana anterior"
    paste0("Auditando hasta ayer ", dia_ayer_nombre, " (Hoy ", tolower(dia_actual_nombre), ": Con Equipo 5:30 PM · Sin Equipo 6:30 PM)")
  }
}

obtener_texto_corte_auditoria_corto <- function(sem_eval = NULL, sem_actual_ref = NULL) {
  ahora_lima <- lubridate::now(tzone = "America/Lima")
  hoy_lima <- as.Date(ahora_lima, tz = "America/Lima")
  sem_actual_lima <- if (!is.null(sem_actual_ref) && !is.na(sem_actual_ref)) as.integer(sem_actual_ref) else as.integer(lubridate::isoweek(hoy_lima))
  wday_hoy <- lubridate::wday(hoy_lima, week_start = 1)
  hora_min <- lubridate::hour(ahora_lima) * 60 + lubridate::minute(ahora_lima)
  es_pasada_530 <- hora_min >= (17 * 60 + 30)
  es_pasada_630 <- hora_min >= (18 * 60 + 30)
  
  if (is.null(sem_eval)) return("Consolidado")
  if (sem_eval < sem_actual_lima) {
    return("Semana cerrada")
  }
  
  nombres_cortos <- c("Lun", "Mar", "Mié", "Jue", "Vie", "Sáb", "Dom")
  dia_actual_c <- if (wday_hoy >= 1 && wday_hoy <= 7) nombres_cortos[wday_hoy] else "Hoy"
  dia_ayer_c <- if (wday_hoy > 1) nombres_cortos[wday_hoy - 1] else "Sem ant"
  
  if (es_pasada_630) {
    paste0("Hasta Hoy (", dia_actual_c, ") 18:30")
  } else if (es_pasada_530) {
    paste0("Hasta Hoy (", dia_actual_c, ") 17:30 (Eq)")
  } else {
    paste0("Hasta Ayer (", dia_ayer_c, ")")
  }
}

SEM_ACTUAL_INICIAL <- tryCatch(obtener_semana_actual_onedrive(), error = function(e) as.integer(lubridate::isoweek(Sys.Date())))
if (is.na(SEM_ACTUAL_INICIAL) || SEM_ACTUAL_INICIAL < 1L) SEM_ACTUAL_INICIAL <- as.integer(lubridate::isoweek(Sys.Date()))
SEMS_INICIAL_LIST <- sort(unique(seq(from = max(SEM_ACTUAL_INICIAL, 11L), to = 11L, by = -1L)), decreasing = TRUE)
SEMS_INICIAL_LABELS <- paste("Semana", SEMS_INICIAL_LIST)
SEMS_INICIAL_LABELS[SEMS_INICIAL_LIST == SEM_ACTUAL_INICIAL] <- paste0("Semana ", SEM_ACTUAL_INICIAL, " (Actual)")
SEMS_INICIAL_CHOICES <- c(setNames(as.character(SEMS_INICIAL_LIST), SEMS_INICIAL_LABELS), "Todas las semanas" = "todas")

calcular_lunes_semana <- function(sem_num, anio = 2026) {
  primer_dia <- as.Date(paste0(anio, "-01-04"))
  lunes_sem1 <- primer_dia - (lubridate::wday(primer_dia, week_start = 1) - 1L)
  lunes_sem1 + lubridate::weeks(sem_num - 1L)
}

aplicar_pipeline_conteo <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  estandarizar_dataset_conteo(df)
}

detectar_excel_local <- function() {
  posibles_directorios <- c(".", getwd(), file.path(getwd(), "conteo"), "d:/ACP/conteo")
  for (d in posibles_directorios) {
    if (dir.exists(d)) {
      archivos <- list.files(d, pattern = "\\.(xlsx|xls)$", full.names = TRUE, ignore.case = TRUE)
      archivos <- archivos[!grepl("^[~$]", basename(archivos))]
      conteo_match <- archivos[grepl("conteo", basename(archivos), ignore.case = TRUE)]
      conteo_match <- conteo_match[!grepl("Conteo_de_Fruta_(2026|test)", basename(conteo_match), ignore.case = TRUE)]
      if (length(conteo_match) > 0) return(conteo_match[1])
      archivos_rep <- archivos[!grepl("PROGRAMACIONES|Conteo_de_Fruta_(2026|test)", basename(archivos), ignore.case = TRUE)]
      if (length(archivos_rep) > 0) return(archivos_rep[1])
    }
  }
  NULL
}

# ------------------------------------------------------------------------------
# UI DEFINITION (EMIL KOWALSKI DESIGN SYSTEM)
# ------------------------------------------------------------------------------

ui <- tagList(
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"
    ),
    tags$link(rel = "stylesheet", href = "maplibre-gl.css"),
    tags$link(rel = "stylesheet", href = "styles.css?v=28"),
    tags$script(HTML(paste0(
      "window.CONTEO_GOOGLE_AUTH = ", jsonlite::toJSON(list(
        clientId = GOOGLE_OAUTH_CLIENT_ID,
        domain   = GOOGLE_DOMINIO_PERMITIDO
      ), auto_unbox = TRUE), ";"
    ))),
    tags$script(src = "https://accounts.google.com/gsi/client", async = NA, defer = NA),
    tags$script(src = "html2canvas.min.js"),
    tags$script(src = "maplibre-gl.js"),
    tags$script(src = "app.js?v=14"),
    tags$script(src = "mapa_conteo_kmz.js?v=4")
  ),
  
  tags$div(
    class = "app-container",
    
    # PANTALLA DE ACCESO CORPORATIVO GOOGLE OAUTH2 (SOLO @acpagro.com)
    tags$div(
      id = "google_auth_gate",
      class = "google-auth-gate",
      tags$div(
        class = "google-auth-card",
        tags$div(
          class = "google-auth-brand",
          tags$img(src = "logo_cerro_prieto.png?v=2", alt = "Agrícola Cerro Prieto", class = "google-auth-logo",
                   onerror = "this.style.display='none';"),
          tags$span(class = "google-auth-env-badge", sprintf("ENTORNO %s", ETIQUETA_ENTORNO_CONTEO))
        ),
        tags$h2(class = "google-auth-title", "Conteo & Auditoría"),
        tags$p(
          class = "google-auth-desc",
          sprintf("Acceso exclusivo para personal de Agrícola Cerro Prieto (@%s). Inicia sesión para sincronizar con Google Drive.", GOOGLE_DOMINIO_PERMITIDO)
        ),
        tags$div(id = "google_auth_error", class = "google-auth-error", style = "display:none;"),
        tags$button(
          id = "btn_google_login_gate",
          type = "button",
          class = "btn-google-signin-acp",
          onclick = "iniciarLoginGoogleACP(true);",
          HTML('<svg width="17" height="17" viewBox="0 0 48 48" aria-hidden="true"><path fill="#EA4335" d="M24 9.5c3.54 0 6.71 1.22 9.21 3.6l6.85-6.85C35.9 2.38 30.47 0 24 0 14.62 0 6.51 5.38 2.56 13.22l7.98 6.19C12.43 13.72 17.74 9.5 24 9.5z"/><path fill="#4285F4" d="M46.98 24.55c0-1.57-.15-3.09-.38-4.55H24v9.02h12.94c-.58 2.96-2.26 5.48-4.78 7.18l7.73 6c4.51-4.18 7.09-10.36 7.09-17.65z"/><path fill="#FBBC05" d="M10.53 28.59c-.48-1.45-.76-2.99-.76-4.59s.27-3.14.76-4.59l-7.98-6.19C.92 16.46 0 20.12 0 24c0 3.88.92 7.54 2.56 10.78l7.97-6.19z"/><path fill="#34A853" d="M24 48c6.48 0 11.93-2.13 15.89-5.81l-7.73-6c-2.15 1.45-4.92 2.3-8.16 2.3-6.26 0-11.57-4.22-13.47-9.91l-7.98 6.19C6.51 42.62 14.62 48 24 48z"/></svg>'),
          tags$span(sprintf("Continuar con Google (@%s)", GOOGLE_DOMINIO_PERMITIDO))
        ),
        tags$div(
          class = "google-auth-footer-note",
          tags$span("Permisos validados directamente con tu cuenta corporativa de Google Drive.")
        )
      )
    ),
    
    # Toast notification container
    tags$div(id = "sonner_container", class = "ek-toast-container"),
    
    # Loader Overlay de Consolidación
    tags$div(
      id = "consolidar_loader_overlay",
      class = "consolidar-loader-overlay",
      tags$div(
        class = "consolidar-loader-card",
        tags$div(
          class = "consolidar-spinner-wrap",
          tags$div(class = "consolidar-spinner-ring")
        ),
        tags$div(id = "consolidar_loader_title", class = "consolidar-loader-title", sprintf("Consolidando en RDS Espejo (%s)...", ETIQUETA_ENTORNO_CONTEO)),
        tags$div(id = "consolidar_loader_step", class = "consolidar-loader-step", sprintf("Actualizando %s y preparando auditoría...", NOMBRE_RDS_ACTIVO)),
        tags$div(
          class = "consolidar-progress-track",
          tags$div(class = "consolidar-progress-bar")
        )
      )
    ),
    
    # TOP HEADER (MINIMALISTA • ALTA SEÑAL, CERO RUIDO)
    tags$header(
      class = "top-header",
      tags$div(
        class = "brand-cluster",
        tags$div(
          class = "brand-logo-wrap",
          tags$img(src = "logo_cerro_prieto.png?v=2", alt = "Cerro Prieto", class = "brand-logo",
                   onerror = "this.style.display='none'; this.nextElementSibling.style.display='flex';"),
          tags$div(class = "brand-fallback-logo", style = "display:none;", "CP")
        ),
        tags$div(
          class = "brand-title-wrap",
          tags$div(
            class = "title-badge-row",
            tags$h1(class = "brand-title", "Conteo & Auditoría"),
            tags$span(class = "brand-sep", "/"),
            tags$span(class = paste0("brand-env-pill", if (ES_ENTORNO_PROD) " is-prod" else ""), ETIQUETA_ENTORNO_CONTEO)
          ),
          tags$p(class = "brand-subtext", "Campaña 26–27 · Programación, Mapa y Base Histórica")
        )
      ),
      tags$div(
        class = "header-actions-cluster",
        tags$div(
          class = "header-status-wrap",
          uiOutput("ui_header_status", inline = TRUE)
        ),
        tags$button(
          id = "btn_toggle_upload_drawer",
          type = "button",
          class = "ek-header-btn",
          `aria-expanded` = "false",
          onclick = "toggleUploadCard();",
          title = "Cargar o actualizar archivo Excel semanal",
          "Subir reporte"
        ),
        actionButton(
          "btn_sync_onedrive",
          label = "Sincronizar",
          class = "ek-header-btn",
          title = "Sincronizar OneDrive y Base Histórica en Google Drive"
        ),
        if (!ES_ENTORNO_PROD) {
          actionButton(
            "btn_actualizar_test_desde_prod",
            label = "Actualizar Test",
            class = "ek-header-btn is-test-refresh",
            title = "Actualizar Conteo_de_Fruta_test.xlsx y conteo_bd_test.rds desde Conteo_de_Fruta_2026.xlsx"
          )
        },
        uiOutput("ui_floating_consolidar", inline = TRUE),
        uiOutput("ui_google_user_pill", inline = TRUE)
      )
    ),
    
    # FULL-WIDTH STACKED LAYOUT
    tags$div(
      class = "main-layout",
      
      # DRAWER SUPERIOR COLAPSABLE: oculto a 0px cuando está colapsado, se abre al clic o al arrastrar archivo
      tags$div(
        id = "sidebar_upload_card",
        class = "sidebar-card upload-card ek-upload-drawer is-collapsed",
        
        tags$div(
          class = "upload-card-header",
          onclick = "toggleUploadCard();",
          title = "Haz clic para cerrar el panel de carga",
          tags$div(
            class = "upload-card-header-left",
            tags$div(
              class = "upload-header-text",
              tags$div(
                class = "upload-header-title-row",
                tags$span(class = "upload-header-title", "Cargar reporte semanal"),
                uiOutput("ui_upload_header_badge", inline = TRUE)
              ),
              uiOutput("ui_upload_header_sub", inline = TRUE)
            )
          ),
          tags$div(
            class = "upload-card-header-right",
            tags$span(class = "upload-toggle-hint", id = "upload_toggle_hint", "Esc para cerrar"),
            tags$button(
              type = "button",
              class = "btn-upload-close",
              `aria-label` = "Cerrar panel de carga",
              HTML('<svg width="14" height="14" viewBox="0 0 14 14" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"><path d="M3 3l8 8M11 3l-8 8"/></svg>')
            )
          )
        ),
        
        tags$div(
          id = "upload_collapsible_body",
          class = "upload-collapsible-body",
          tags$div(
            class = "ek-upload-drawer-grid",
            tags$div(
              id = "dropzone_card",
              class = "dropzone-card",
              
              tags$div(
                id = "dropzone_loader_overlay",
                class = "dropzone-loader-overlay",
                tags$div(
                  class = "dropzone-spinner-wrap",
                  tags$div(class = "dropzone-spinner")
                ),
                tags$div(id = "dropzone_loader_title", class = "dropzone-loader-title", "Cargando archivo..."),
                tags$div(id = "dropzone_loader_step", class = "dropzone-loader-step", "Procesando estructura y datos..."),
                tags$div(
                  class = "dropzone-progress-track",
                  tags$div(class = "dropzone-progress-bar")
                )
              ),
              
              tags$div(class = "dropzone-label", "Arrastra tu archivo de Conteo aquí"),
              tags$div(class = "dropzone-hint", "Formatos compatibles: .xlsx, .xls · Se procesa al instante"),
              tags$div(class = "dropzone-btn-pill", "Seleccionar archivo"),
              tags$div(
                class = "dropzone-input-overlay",
                fileInput("archivo_excel", label = NULL, accept = c(".xlsx", ".xls"), buttonLabel = "Examinar...", placeholder = "Seleccionar archivo...")
              )
            ),
            tags$div(
              class = "ek-upload-drawer-side",
              uiOutput("ui_file_metadata"),
              uiOutput("ui_sidebar_sample_link")
            )
          )
        )
      ),
      
      # BARRA HORIZONTAL DE FILTROS MAESTROS (LIMPIA, UNA SOLA FILA)
      tags$section(
        class = "ek-filter-bar",
        tags$div(
          class = "ek-filter-grid",
          
          # 1. Semana
          tags$div(
            class = "ek-filter-cell",
            tags$label(class = "config-label", "Semana"),
            selectInput(
              "filtro_master_semana",
              label = NULL,
              choices = SEMS_INICIAL_CHOICES,
              selected = as.character(SEM_ACTUAL_INICIAL),
              width = "100%"
            )
          ),
          
          # 2. Día
          tags$div(
            class = "ek-filter-cell",
            tags$label(class = "config-label", "Día"),
            selectInput(
              "filtro_master_dia",
              label = NULL,
              choices = c("Todos los días" = "", "Lunes" = "Lunes", "Martes" = "Martes", "Miércoles" = "Miércoles", "Jueves" = "Jueves", "Viernes" = "Viernes"),
              selected = "",
              width = "100%"
            )
          ),
          
          # 3. Módulo
          tags$div(
            class = "ek-filter-cell",
            tags$label(class = "config-label", "Módulo"),
            selectInput(
              "filtro_master_modulo",
              label = NULL,
              choices = c("Todos los módulos" = ""),
              selected = "",
              width = "100%"
            )
          ),
          
          # 4. DNI - Evaluador (con espacio generoso en laptops)
          tags$div(
            class = "ek-filter-cell is-wide",
            tags$label(class = "config-label", "DNI - Evaluador"),
            selectizeInput(
              "filtro_master_trabajador",
              label = NULL,
              choices = c("Todos los evaluadores" = ""),
              options = list(placeholder = "Buscar DNI o nombre..."),
              width = "100%"
            )
          ),
          
          # 5. Acciones + Popover "Filtros" (Turno, Válvula, Evaluación)
          tags$div(
            class = "ek-filter-actions",
            tags$div(
              class = "ek-more-filters-wrap",
              tags$button(
                id = "btn_toggle_more_filters",
                type = "button",
                class = "ek-bar-btn is-ghost ek-more-filters-btn",
                title = "Filtrar por Turno, Válvula o Tipo de Evaluación",
                HTML('<svg width="13" height="13" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" style="margin-right:5px;" aria-hidden="true"><path d="M2 3.5h12M4.5 8h7M6.5 12.5h3"/></svg>'),
                tags$span("Filtros"),
                tags$span(id = "badge_more_filters", class = "ek-more-filters-badge", style = "display:none;", "0")
              ),
              tags$div(
                id = "popover_more_filters",
                class = "ek-more-filters-popover",
                tags$div(
                  class = "ek-more-filters-head",
                  tags$span("Filtros avanzados"),
                  tags$button(type = "button", class = "ek-more-filters-close", onclick = "document.getElementById('popover_more_filters').classList.remove('is-open');", "×")
                ),
                tags$div(
                  class = "ek-more-filters-body",
                  tags$div(
                    class = "ek-filter-cell",
                    tags$label(class = "config-label", "Turno"),
                    selectInput(
                      "filtro_master_turno",
                      label = NULL,
                      choices = c("Todos" = ""),
                      selected = "",
                      width = "100%"
                    )
                  ),
                  tags$div(
                    class = "ek-filter-cell",
                    tags$label(class = "config-label", "Válvula"),
                    selectInput(
                      "filtro_master_valvula",
                      label = NULL,
                      choices = c("Todas" = ""),
                      selected = "",
                      width = "100%"
                    )
                  ),
                  tags$div(
                    class = "ek-filter-cell",
                    tags$label(class = "config-label", "Evaluación"),
                    selectInput(
                      "filtro_master_labor",
                      label = NULL,
                      choices = c("Flores y Fases" = "", "Conteo de Flores" = "Conteo de Flores", "Conteo de Fases" = "Conteo de Fases"),
                      selected = "",
                      width = "100%"
                    )
                  )
                )
              )
            ),
            actionButton("btn_limpiar_todo", label = "Limpiar", class = "ek-bar-btn is-ghost", title = "Restablecer filtros"),
            downloadButton("btn_export_excel", label = "Excel", class = "ek-bar-btn is-ghost", title = "Exportar pestaña activa (.xlsx)"),
            downloadButton("btn_export_csv", label = "CSV", class = "ek-bar-btn is-ghost", title = "Exportar pestaña activa (.csv)")
          )
        )
      ),
      
      # FULL-WIDTH MAIN PANEL: KPIs, Tablas & Mapa 2D
      tags$main(
        class = "content-panel",
        
        # Franja unificada de KPIs dinámicos por pestaña
        uiOutput("ui_kpi_strip"),
        
        # Contenedor Principal de Tablas y Mapa
        tags$div(
          class = "table-card",
          
          # Barra de Pestañas (Tipografía limpia + contador tabular)
          tags$div(
            class = "ek-tab-bar",
            tags$div(
              class = "ek-tabs-list",
              
              tags$button(
                id = "tab_btn_datos",
                class = "ek-tab-button is-active",
                onclick = "Shiny.setInputValue('active_tab', 'datos', {priority: 'event'}); $('.ek-tab-button').removeClass('is-active'); $(this).addClass('is-active');",
                tags$span("Datos"),
                uiOutput("ui_tab_datos_badge", inline = TRUE)
              ),
              
              tags$button(
                id = "tab_btn_mapa",
                class = "ek-tab-button",
                onclick = "Shiny.setInputValue('active_tab', 'mapa', {priority: 'event'}); $('.ek-tab-button').removeClass('is-active'); $(this).addClass('is-active');",
                tags$span("Mapa"),
                uiOutput("ui_tab_mapa_badge", inline = TRUE)
              ),
              
              tags$button(
                id = "tab_btn_validacion",
                class = "ek-tab-button",
                onclick = "Shiny.setInputValue('active_tab', 'validacion', {priority: 'event'}); $('.ek-tab-button').removeClass('is-active'); $(this).addClass('is-active');",
                tags$span("Validación"),
                uiOutput("ui_tab_validacion_badge", inline = TRUE)
              ),
              
              tags$button(
                id = "tab_btn_programacion",
                class = "ek-tab-button",
                onclick = "Shiny.setInputValue('active_tab', 'programacion', {priority: 'event'}); $('.ek-tab-button').removeClass('is-active'); $(this).addClass('is-active');",
                tags$span("Programación"),
                uiOutput("ui_tab_prog_badge", inline = TRUE)
              ),
              
              if (!ES_ENTORNO_PROD) {
                tags$button(
                  id = "tab_btn_comparar_prod",
                  class = "ek-tab-button",
                  onclick = "Shiny.setInputValue('active_tab', 'comparar_prod', {priority: 'event'}); $('.ek-tab-button').removeClass('is-active'); $(this).addClass('is-active');",
                  tags$span("Comparar Prod"),
                  uiOutput("ui_tab_comparar_badge", inline = TRUE)
                )
              }
            ),
            
            tags$div(
              class = "table-toolbar-right",
              uiOutput("ui_toolbar_right_info")
            )
          ),
          
          uiOutput("ui_main_content")
        )
      )
    )
  )
)

# ------------------------------------------------------------------------------
# SERVER LOGIC
# ------------------------------------------------------------------------------

server <- function(input, output, session) {
  
  rv <- reactiveValues(
    path = NULL,
    filename = NULL,
    file_size = 0,
    sheets = character(0),
    active_sheet = NULL,
    skip_rows = 0,
    raw_data = NULL,
    bd_lote_activo = NULL,
    processed_data = NULL,
    lote_omitidos_n = 0L,
    fechas_ultimo_archivo = as.Date(character(0)),
    filas_originales = 0,
    is_loading = FALSE,
    loading_step = "Iniciando...",
    last_load_time = NULL,
    active_tab = "datos",
    validacion_subtab = "faltante",
    validacion_alcance = "archivo",
    datos_alcance = "archivo",
    vista_activa = "general"
  )
  
  rv_errores_originales <- reactiveVal(cargar_registro_errores_rds())
  
  rv_audit <- reactiveValues(
    labor = "flores",         # "flores", "fases", "evaluadores" o "resumen_errores"
    subtab = "datos",         # "datos", "digitacion", "mala_eval", "duplicidad", "noprog" | "resumen_evals", "registro_originales", "ranking" | "resumen_errores"
    alcance = "archivo",      # "archivo" (solo archivo consolidado) o "todos" (toda la semana)
    res_labor = "todos",      # filtro de la pestaña Resumen de Errores: "todos", "flores" o "fases"
    umbral_mala_eval = 30     # % variación máxima permitida vs evaluación anterior
  )
  
  rv_dig_modal <- reactiveValues(
    row = NULL,
    labor = "flores",
    serie = NULL,
    modo = "digitacion",      # "digitacion", "mala_eval", "duplicidad", "noprog", "datos"
    filas_edicion = NULL,
    edit_row_key = NULL,
    edit_row_lbl = "",
    categoria_edicion = "Error de Digitación",
    detalle_error_orig = ""
  )
  
  rv_mapa <- reactiveValues(
    modo = "auditoria",            # "auditoria" | "dia" | "calor"
    labor = "ambas",               # "ambas" (Conteo + Fases) | "Conteo de Flores" | "Conteo de Fases"
    metrica = "Botones Florales",  # métrica fenológica para mapa de calor
    valvula_click = NULL
  )
  
  rv_prog <- reactiveValues(
    data = NULL,
    metadatos = NULL,
    resumen = NULL,
    is_syncing = FALSE,
    ultima_sync = NULL
  )
  
  rv_conteo_hist <- reactiveValues(
    data = NULL,
    bd_raw = NULL,
    ultima_sync = NULL
  )
  
  rv_auth <- reactiveValues(
    authenticated = FALSE,
    email         = NULL,
    name          = NULL,
    picture       = NULL,
    access_token  = NULL,
    expires_at    = NULL
  )
  
  rv_consolidacion <- reactiveValues(
    analisis = NULL,
    df_nuevas = NULL,
    df_lote_mapped = NULL,
    n_pendientes_nuevas = 0L,
    n_pendientes_existentes = 0L,
    cambios_sin_volcar = 0L,
    pendiente_excel = FALSE,
    excel_guardado = FALSE,
    is_processing = FALSE
  )
  
  # ----------------------------------------------------------------------------
  # AUTENTICACIÓN CORPORATIVA GOOGLE OAUTH2 (VALIDACIÓN SERVIDOR @acpagro.com)
  # ----------------------------------------------------------------------------
  observeEvent(input$google_oauth_token_payload, {
    tryCatch({
      payload <- input$google_oauth_token_payload
      tok <- if (is.list(payload) && !is.null(payload$access_token)) as.character(payload$access_token) else ""
      exp_sec <- if (is.list(payload) && !is.null(payload$expires_in)) suppressWarnings(as.numeric(payload$expires_in)) else 3500
      if (is.na(exp_sec) || exp_sec <= 0) exp_sec <- 3500
      es_silencioso <- is.list(payload) && isTRUE(payload$silent)
      
      chk <- validar_token_google_usuario(tok, dominio_permitido = GOOGLE_DOMINIO_PERMITIDO)
      if (!isTRUE(chk$valid)) {
        rv_auth$authenticated <- FALSE
        rv_auth$access_token  <- NULL
        rv_auth$email         <- NULL
        rv_auth$name          <- NULL
        rv_auth$picture       <- NULL
        rv_auth$expires_at    <- NULL
        
        session$sendCustomMessage("setGoogleAuthUIState", list(
          authenticated = FALSE,
          clearStorage  = TRUE,
          error         = chk$reason
        ))
        if (!es_silencioso) {
          session$sendCustomMessage("showSonnerToast", list(
            type        = "error",
            title       = "Acceso restringido",
            description = chk$reason
          ))
        }
        return()
      }
      
      rv_auth$authenticated <- TRUE
      rv_auth$email         <- chk$email
      rv_auth$name          <- chk$name
      rv_auth$picture       <- chk$picture
      rv_auth$access_token  <- chk$access_token
      rv_auth$expires_at    <- Sys.time() + exp_sec
      options(conteo_oauth_token = chk$access_token)
      tryCatch(rv_errores_originales(cargar_registro_errores_rds(access_token = chk$access_token)), error = function(e) NULL)
      
      session$sendCustomMessage("setGoogleAuthUIState", list(authenticated = TRUE))
      
      # Cargar / refrescar BD Espejo RDS con el token autenticado si aún no se cargó
      if (is.null(rv_conteo_hist$bd_raw) || nrow(rv_conteo_hist$bd_raw) == 0) {
        bd_raw <- tryCatch(
          cargar_bd_espejo_rds(forzar_descarga = !dir.exists(DIR_CONTEO_DRIVE_G), forzar_desde_excel = FALSE, access_token = chk$access_token),
          error = function(e) NULL
        )
        if (!is.null(bd_raw) && nrow(bd_raw) > 0) {
          rv_conteo_hist$bd_raw <- bd_raw
          rv_conteo_hist$data <- normalizar_conteo_bd(bd_raw)
          rv_conteo_hist$ultima_sync <- Sys.time()
          actualizar_opciones_semanas()
        }
      }
      
      if (!es_silencioso) {
        session$sendCustomMessage("showSonnerToast", list(
          type        = "success",
          title       = paste("Bienvenido,", chk$name),
          description = sprintf("Sesión corporativa verificada (%s) con acceso a Google Drive.", chk$email)
        ))
      }
    }, error = function(e) {
      msg_err <- paste("Error validando sesión Google:", as.character(e$message))
      message("[AUTH ERROR] ", msg_err)
      session$sendCustomMessage("setGoogleAuthUIState", list(
        authenticated = FALSE,
        clearStorage  = FALSE,
        error         = msg_err
      ))
    })
  })
  
  observeEvent(input$google_oauth_logout, {
    rv_auth$authenticated <- FALSE
    rv_auth$access_token  <- NULL
    rv_auth$email         <- NULL
    rv_auth$name          <- NULL
    rv_auth$picture       <- NULL
    rv_auth$expires_at    <- NULL
    session$sendCustomMessage("setGoogleAuthUIState", list(authenticated = FALSE, clearStorage = TRUE))
    session$sendCustomMessage("showSonnerToast", list(
      type        = "info",
      title       = "Sesión cerrada",
      description = "Se desconectó tu cuenta corporativa de Google Drive."
    ))
  })
  
  output$ui_google_user_pill <- renderUI({
    if (!isTRUE(rv_auth$authenticated) || is.null(rv_auth$email)) {
      return(
        tags$button(
          type = "button",
          class = "ek-header-btn is-google-connect",
          onclick = "iniciarLoginGoogleACP(true);",
          title = sprintf("Iniciar sesión con Google (@%s)", GOOGLE_DOMINIO_PERMITIDO),
          "Conectar Google"
        )
      )
    }
    
    iniciales <- toupper(substr(gsub("[^A-Za-z]", "", rv_auth$name), 1, 2))
    if (!nzchar(iniciales)) iniciales <- "AC"
    nombre_corto <- strsplit(rv_auth$name, "\\s+")[[1]][1]
    token_expirado <- !is.null(rv_auth$expires_at) && Sys.time() > (rv_auth$expires_at - 120)
    
    tags$div(
      class = paste0("ek-google-user-pill", if (token_expirado) " is-expiring" else ""),
      title = paste0(rv_auth$email, if (token_expirado) " (Sesión por expirar: haz clic para renovar)" else " · Conectado a Google Drive"),
      if (!is.null(rv_auth$picture) && nzchar(rv_auth$picture)) {
        tags$img(src = rv_auth$picture, class = "ek-google-avatar", referrerpolicy = "no-referrer",
                 onerror = "this.style.display='none';")
      } else {
        tags$span(class = "ek-google-avatar-fallback", iniciales)
      },
      tags$span(class = "ek-google-user-name", nombre_corto),
      if (token_expirado) {
        tags$button(
          type = "button",
          class = "ek-google-pill-text-btn is-renew",
          onclick = "iniciarLoginGoogleACP(false);",
          title = "Renovar token de Google Drive",
          "Renovar"
        )
      },
      tags$button(
        type = "button",
        class = "ek-google-pill-text-btn",
        onclick = "cerrarSesionGoogleACP();",
        title = "Cerrar sesión",
        "Salir"
      )
    )
  })
  
  rv_master_dni <- reactiveVal(NULL)
  
  observe({
    m <- tryCatch(obtener_master_dni(), error = function(e) NULL)
    if (!is.null(m) && nrow(m) > 0) {
      rv_master_dni(m)
    }
  })
  
  master_dni_universe <- reactive({
    if (!is.null(rv_master_dni())) rv_master_dni() else tryCatch(obtener_master_dni(), error = function(e) NULL)
  })
  
  # Sincronizar pestaña activa desde JS
  observeEvent(input$active_tab, {
    rv$active_tab <- input$active_tab
  })
  
  # ----------------------------------------------------------------------------
  # CARGA INICIAL DE CONTEO HISTÓRICO DESDE RDS ESPEJO (TEST / PRODUCCIÓN)
  # ----------------------------------------------------------------------------
  observe({
    bd_raw <- tryCatch(cargar_bd_espejo_rds(forzar_descarga = FALSE, forzar_desde_excel = FALSE), error = function(e) NULL)
    if (!is.null(bd_raw) && nrow(bd_raw) > 0) {
      rv_conteo_hist$bd_raw <- bd_raw
      rv_conteo_hist$data <- normalizar_conteo_bd(bd_raw)
      rv_conteo_hist$ultima_sync <- Sys.time()
      actualizar_opciones_semanas()
    }
  })
  
  # ----------------------------------------------------------------------------
  # DATASET CONSOLIDADO ACTIVO DE CONTEO
  # Combina la base histórica de Red G: con el archivo que el usuario suba
  # Si el usuario sube un archivo para la semana actual, ese archivo actualiza dicha semana
  # ----------------------------------------------------------------------------
  # Semana actual vigente determinada dinámicamente desde OneDrive
  semana_actual_onedrive <- reactive({
    sem_od <- tryCatch(obtener_semana_actual_onedrive(rv_prog$data), error = function(e) NA_integer_)
    if (is.na(sem_od) || sem_od < 1L) SEM_ACTUAL_INICIAL else as.integer(sem_od)
  })
  
  # Clave de fusión incremental (preserva días ya consolidados en RDS cuando se sube un Excel diario/parcial)
  clave_fusion_conteo <- function(df) {
    if (is.null(df) || nrow(df) == 0) return(character(0))
    dni_v <- if ("DNI" %in% names(df)) {
      d <- trimws(as.character(df$DNI))
      d <- sub("\\.0+$", "", d)
      sub("^0+", "", d)
    } else rep("", nrow(df))
    paste(generar_clave_conteo_bd(df), dni_v, sep = "___")
  }
  
  conteo_consolidado_activo <- reactive({
    df_hist <- rv_conteo_hist$data
    df_sub  <- rv$processed_data
    
    if (is.null(df_hist) && is.null(df_sub)) return(NULL)
    if (is.null(df_sub) || nrow(df_sub) == 0) return(df_hist)
    if (is.null(df_hist) || nrow(df_hist) == 0) return(df_sub)
    
    if (!("Semana_Num" %in% names(df_sub)) || all(is.na(df_sub$Semana_Num))) {
      sem_actual <- semana_actual_onedrive()
      df_sub <- df_sub %>% mutate(Semana_Num = sem_actual)
    }
    
    # Fusión incremental por clave de registro (Fecha + Módulo + Turno + Válvula + Variedad + Punto + Labor + DNI):
    # conserva intactos los días previos ya corregidos/consolidados en RDS (ej. Lunes-Miércoles)
    # al subir un Excel parcial (ej. solo Jueves), evitando que reaparezcan faltantes de días ya cerrados.
    keys_sub  <- clave_fusion_conteo(df_sub)
    keys_hist <- clave_fusion_conteo(df_hist)
    df_hist_keep <- df_hist[!(keys_hist %in% keys_sub), , drop = FALSE]
    bind_rows(df_sub, df_hist_keep)
  })
  
  # ----------------------------------------------------------------------------
  # CARGA INICIAL DE PROGRAMACIONES & ACTUALIZACIÓN DE SELECTORES
  # ----------------------------------------------------------------------------
  actualizar_opciones_semanas <- function(df_p = NULL, forzar_a_actual = FALSE) {
    if (!is.null(df_p) && is.data.frame(df_p) && nrow(df_p) > 0) {
      rv_prog$data <- filtrar_programacion_evaluable(df_p)
    }
    sem_act <- tryCatch(obtener_semana_actual_onedrive(if (!is.null(df_p)) df_p else isolate(rv_prog$data)), error = function(e) SEM_ACTUAL_INICIAL)
    if (is.na(sem_act) || sem_act < 1L) sem_act <- SEM_ACTUAL_INICIAL
    sem_act_chr <- as.character(sem_act)
    
    sems_hist <- if (!is.null(isolate(rv_conteo_hist$data))) isolate(rv_conteo_hist$data)$Semana_Num else integer(0)
    sems_prog <- if (!is.null(isolate(rv_prog$data))) isolate(rv_prog$data)$Semana_Num else integer(0)
    sems_sub  <- if (!is.null(isolate(rv$processed_data))) isolate(rv$processed_data)$Semana_Num else integer(0)
    
    semanas_disp <- sort(unique(na.omit(as.integer(c(sem_act, sems_hist, sems_prog, sems_sub)))), decreasing = TRUE)
    if (length(semanas_disp) == 0) semanas_disp <- seq(from = max(sem_act, 11L), to = 11L, by = -1L)
    
    nombres_sem <- paste0("Semana ", semanas_disp)
    nombres_sem[semanas_disp == sem_act] <- paste0("Semana ", sem_act, " (Actual)")
    
    choices_sem <- c(
      setNames(as.character(semanas_disp), nombres_sem),
      "Todas las semanas" = "todas"
    )
    
    current_sel_sem <- isolate(input$filtro_master_semana)
    if (isTRUE(forzar_a_actual) || is.null(current_sel_sem) || !nzchar(current_sel_sem) || !(current_sel_sem %in% choices_sem)) {
      current_sel_sem <- sem_act_chr
    }
    
    updateSelectInput(session, "filtro_master_semana", choices = choices_sem, selected = current_sel_sem)
  }
  
  # Actualizar dinámicamente los trabajadores y módulos según la semana seleccionada
  # REGLA ACP: El filtro de trabajadores muestra ÚNICAMENTE los programados/evaluando en la semana
  observe({
    req(rv_prog$data)
    df_p_all <- rv_prog$data
    sem_sel <- input$filtro_master_semana
    df_conteo <- conteo_consolidado_activo()
    
    # 1. Filtrar programación a la semana seleccionada
    df_p_sem <- if (!is.null(sem_sel) && nzchar(sem_sel) && sem_sel != "todas") {
      df_p_all %>% filter(Semana_Num == as.integer(sem_sel))
    } else {
      df_p_all
    }
    
    # 2. Filtrar conteo a la semana seleccionada
    df_c_sem <- if (!is.null(df_conteo) && nrow(df_conteo) > 0) {
      if (!is.null(sem_sel) && nzchar(sem_sel) && sem_sel != "todas") {
        if ("Semana_Num" %in% names(df_conteo)) {
          df_conteo %>% filter(Semana_Num == as.integer(sem_sel))
        } else {
          col_eval <- names(df_conteo)[grepl("^fecha.*eval", names(df_conteo), ignore.case = TRUE)][1]
          fechas_c <- extraer_solo_fecha(df_conteo[[col_eval]])
          df_conteo[which(!is.na(fechas_c) & lubridate::isoweek(fechas_c) == as.integer(sem_sel)), , drop = FALSE]
        }
      } else {
        df_conteo
      }
    } else {
      NULL
    }
    
    # 3. Extraer solo los trabajadores y evaluadores de la semana seleccionada (etiqueta: DNI - Nombre)
    norm_dni_f <- function(x) {
      s <- trimws(as.character(x))
      s[is.na(s)] <- ""
      sub("\\.0+$", "", s)
    }
    mapa_dni_nom <- tibble(DNI = character(0), Nombre = character(0))
    if ("Trabajador" %in% names(df_p_sem)) {
      d_p_vec <- if ("DNI_o_Codigo" %in% names(df_p_sem)) norm_dni_f(df_p_sem$DNI_o_Codigo) else rep("", nrow(df_p_sem))
      mapa_dni_nom <- bind_rows(mapa_dni_nom, tibble(DNI = d_p_vec, Nombre = trimws(as.character(df_p_sem$Trabajador))))
    }
    if (!is.null(df_c_sem) && "Nombres" %in% names(df_c_sem)) {
      d_c_vec <- if ("DNI" %in% names(df_c_sem)) norm_dni_f(df_c_sem$DNI) else rep("", nrow(df_c_sem))
      mapa_dni_nom <- bind_rows(mapa_dni_nom, tibble(DNI = d_c_vec, Nombre = trimws(as.character(df_c_sem$Nombres))))
    }
    m_dni_ref <- tryCatch(rv_master_dni(), error = function(e) NULL)
    if (!is.null(m_dni_ref) && nrow(m_dni_ref) > 0 && all(c("DNI", "Nombre_Completo") %in% names(m_dni_ref))) {
      mapa_dni_nom <- bind_rows(mapa_dni_nom, tibble(DNI = norm_dni_f(m_dni_ref$DNI), Nombre = trimws(as.character(m_dni_ref$Nombre_Completo))))
    }
    
    trabs_prog <- unique(na.omit(df_p_sem$Trabajador))
    trabs_prog <- trabs_prog[nzchar(trabs_prog) & trabs_prog != "No asignado"]
    evals_conteo <- if (!is.null(df_c_sem) && "Nombres" %in% names(df_c_sem)) unique(na.omit(df_c_sem$Nombres)) else character(0)
    todos_trabs <- sort(unique(trimws(c(trabs_prog, evals_conteo))))
    todos_trabs <- todos_trabs[nzchar(todos_trabs)]
    
    dni_por_nom <- mapa_dni_nom %>%
      filter(nzchar(Nombre), nzchar(DNI), grepl("^[0-9]{6,12}$", DNI)) %>%
      distinct(Nombre, .keep_all = TRUE)
    dnis_match <- dni_por_nom$DNI[match(todos_trabs, dni_por_nom$Nombre)]
    labels_trab <- ifelse(!is.na(dnis_match) & nzchar(dnis_match), paste0(dnis_match, " - ", todos_trabs), todos_trabs)
    
    curr_trab <- isolate(input$filtro_master_trabajador)
    sel_trab <- if (!is.null(curr_trab) && curr_trab %in% todos_trabs) curr_trab else ""
    
    label_vacio <- if (!is.null(sem_sel) && sem_sel != "todas") {
      paste0("Todos (Sem ", sem_sel, ": ", length(todos_trabs), " pers.)")
    } else {
      paste0("Todos (Consolidado: ", length(todos_trabs), " pers.)")
    }
    
    choices_trab <- if (length(todos_trabs) > 0) {
      c(setNames("", label_vacio), setNames(todos_trabs, labels_trab))
    } else {
      setNames("", label_vacio)
    }
    
    updateSelectizeInput(
      session,
      "filtro_master_trabajador",
      choices = choices_trab,
      selected = sel_trab,
      server = TRUE
    )
    
    # 4. Actualizar también módulos de la semana seleccionada (protegido contra vector vacío)
    mods_p <- if ("Modulo" %in% names(df_p_sem)) df_p_sem$Modulo else character(0)
    mods_c <- if (!is.null(df_c_sem) && "Modulo" %in% names(df_c_sem)) df_c_sem$Modulo else character(0)
    mods_ord <- ordenar_modulos_natural(c(mods_p, mods_c))
    mods_ord <- mods_ord[!is.na(mods_ord) & nzchar(trimws(as.character(mods_ord)))]
    
    curr_mod <- isolate(input$filtro_master_modulo)
    sel_mod <- if (!is.null(curr_mod) && length(mods_ord) > 0 && curr_mod %in% mods_ord) curr_mod else ""
    
    choices_mod <- if (length(mods_ord) > 0) {
      c("Todos los módulos" = "", setNames(mods_ord, paste("Módulo", mods_ord)))
    } else {
      c("Todos los módulos" = "")
    }
    
    updateSelectInput(
      session,
      "filtro_master_modulo",
      choices = choices_mod,
      selected = sel_mod
    )
  })
  
  # Actualizar dinámicamente Turno y Válvula en cascada según Semana y Módulo
  observe({
    df_c <- conteo_consolidado_activo()
    df_p <- rv_prog$data
    sem_sel <- input$filtro_master_semana
    mod_sel <- input$filtro_master_modulo
    tur_sel_in <- input$filtro_master_turno
    
    extraer_mtv <- function(df, col_m, col_t, col_v) {
      if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(tibble(M = character(0), T = character(0), V = character(0)))
      if (!is.null(sem_sel) && nzchar(sem_sel) && sem_sel != "todas" && "Semana_Num" %in% names(df)) {
        df <- df[which(df$Semana_Num == as.integer(sem_sel)), , drop = FALSE]
      }
      if (nrow(df) == 0) return(tibble(M = character(0), T = character(0), V = character(0)))
      m_v <- if (col_m %in% names(df)) trimws(as.character(df[[col_m]])) else rep("", nrow(df))
      t_v <- if (col_t %in% names(df)) sub("\\.0+$", "", trimws(as.character(df[[col_t]]))) else rep("", nrow(df))
      v_v <- if (col_v %in% names(df)) sub("\\.0+$", "", trimws(as.character(df[[col_v]]))) else rep("", nrow(df))
      tibble(M = m_v, T = t_v, V = v_v)
    }
    
    mtv <- bind_rows(
      extraer_mtv(df_p, "Modulo", "Turno", "Valvula"),
      extraer_mtv(df_c, "Modulo", "Turno", "Valvula")
    )
    if (!is.null(mod_sel) && nzchar(mod_sel)) {
      mtv <- mtv %>% filter(M == mod_sel)
    }
    
    turs <- unique(mtv$T[!is.na(mtv$T) & nzchar(mtv$T)])
    turs <- turs[order(suppressWarnings(as.numeric(turs)), turs)]
    curr_t <- isolate(input$filtro_master_turno)
    sel_t <- if (!is.null(curr_t) && length(turs) > 0 && curr_t %in% turs) curr_t else ""
    choices_t <- if (length(turs) > 0) {
      c("Todos" = "", setNames(turs, paste("Turno", turs)))
    } else {
      c("Todos" = "")
    }
    updateSelectInput(
      session,
      "filtro_master_turno",
      choices = choices_t,
      selected = sel_t
    )
    
    mtv_v <- if (!is.null(tur_sel_in) && nzchar(tur_sel_in)) mtv %>% filter(T == tur_sel_in) else mtv
    valvs <- unique(mtv_v$V[!is.na(mtv_v$V) & nzchar(mtv_v$V)])
    valvs <- valvs[order(suppressWarnings(as.numeric(valvs)), valvs)]
    curr_v <- isolate(input$filtro_master_valvula)
    sel_v <- if (!is.null(curr_v) && length(valvs) > 0 && curr_v %in% valvs) curr_v else ""
    choices_v <- if (length(valvs) > 0) {
      c("Todas" = "", setNames(valvs, paste("Válv.", valvs)))
    } else {
      c("Todas" = "")
    }
    updateSelectInput(
      session,
      "filtro_master_valvula",
      choices = choices_v,
      selected = sel_v
    )
  })
  
  # Carga ultra-rápida de programaciones desde caché (0.04s)
  observe({
    prog_cache <- tryCatch(cargar_o_sincronizar_programaciones(forzar_descarga_onedrive = FALSE, forzar_reparse = FALSE), error = function(e) NULL)
    if (!is.null(prog_cache) && is.list(prog_cache) && nrow(prog_cache$data) > 0) {
      df_p <- prog_cache$data
      if (!("Origen" %in% names(df_p))) {
        sem_od_ref <- obtener_semana_actual_onedrive(df_p)
        df_p <- df_p %>% mutate(Origen = if_else(Semana_Num == sem_od_ref, "OneDrive (Semana Actual)", "Red G: (Histórico)"))
      }
      rv_prog$data <- filtrar_programacion_evaluable(df_p)
      rv_prog$metadatos <- prog_cache$metadatos
      rv_prog$resumen <- prog_cache$resumen
      rv_prog$ultima_sync <- prog_cache$resumen$ultima_sync
      
      actualizar_opciones_semanas(df_p)
    }
  })
  
  # Sincronización manual en vivo de OneDrive y Red (Programaciones + Conteo Histórico)
  observeEvent(input$btn_sync_onedrive, {
    if (is.null(input$btn_sync_onedrive) || input$btn_sync_onedrive == 0) return()
    
    rv_prog$is_syncing <- TRUE
    
    tryCatch({
      # 1. Sincronizar programaciones (OneDrive semana actual + forzar relectura en Red G: de la semana que se está viendo)
      sem_vista_actual <- suppressWarnings(as.integer(isolate(input$filtro_master_semana)))
      sems_forzar_sync <- if (!is.na(sem_vista_actual)) sem_vista_actual else integer(0)
      res_prog <- cargar_o_sincronizar_programaciones(
        forzar_descarga_onedrive = TRUE,
        forzar_reparse           = TRUE,
        semanas_forzar           = sems_forzar_sync
      )
      if (!is.null(res_prog) && is.list(res_prog) && nrow(res_prog$data) > 0) {
        df_p <- res_prog$data
        if (!("Origen" %in% names(df_p))) {
          sem_od_ref <- obtener_semana_actual_onedrive(df_p)
          df_p <- df_p %>% mutate(Origen = if_else(Semana_Num == sem_od_ref, "OneDrive (Semana Actual)", "Red G: (Histórico)"))
        }
        rv_prog$data <- filtrar_programacion_evaluable(df_p)
        rv_prog$metadatos <- res_prog$metadatos
        rv_prog$resumen <- res_prog$resumen
        rv_prog$ultima_sync <- res_prog$resumen$ultima_sync
        actualizar_opciones_semanas(df_p, forzar_a_actual = is.na(sem_vista_actual))
      }
      
      # 2. Sincronizar catálogo maestro de DNIs y Equipo desde OneDrive
      m_dni_sync <- tryCatch(obtener_master_dni(), error = function(e) NULL)
      if (!is.null(m_dni_sync) && nrow(m_dni_sync) > 0) {
        rv_master_dni(m_dni_sync)
      }
      
      # 3. Sincronizar conteo histórico desde RDS espejo (Drive G: / Google Drive API)
      bd_raw_sync <- cargar_bd_espejo_rds(forzar_descarga = TRUE, forzar_desde_excel = FALSE, access_token = rv_auth$access_token)
      if (!is.null(bd_raw_sync) && nrow(bd_raw_sync) > 0) {
        rv_conteo_hist$bd_raw <- bd_raw_sync
        rv_conteo_hist$data <- normalizar_conteo_bd(bd_raw_sync)
        rv_conteo_hist$ultima_sync <- Sys.time()
      }
      
      rv_prog$is_syncing <- FALSE
      # Mantener el loader activo hasta que Shiny termine de recalcular tablas, KPIs y mapa (shiny:idle)
      session$sendCustomMessage("setConsolidarLoadingState", list(
        loading     = FALSE,
        waitForIdle = TRUE,
        title       = "Actualizando vistas...",
        step        = "Recalculando tablas, KPIs y mapa con la programación sincronizada...",
        toast       = list(
          type        = "success",
          title       = "Sincronización completada",
          description = paste0("Programaciones (", format(nrow(rv_prog$data), big.mark = ","), " filas) y Conteo Histórico (", format(nrow(rv_conteo_hist$data), big.mark = ","), " filas) actualizados.")
        )
      ))
    }, error = function(e) {
      rv_prog$is_syncing <- FALSE
      session$sendCustomMessage("setConsolidarLoadingState", list(
        loading     = FALSE,
        waitForIdle = FALSE,
        toast       = list(
          type        = "error",
          title       = "Error de sincronización",
          description = as.character(e$message)
        )
      ))
    })
  })
  
  # ----------------------------------------------------------------------------
  # ACTUALIZAR COPIA DE ENTORNO TEST (EXCEL TEST + RDS) DESDE PRODUCCIÓN
  # Solo disponible cuando ENTORNO_CONTEO == "test" (!ES_ENTORNO_PROD)
  # ----------------------------------------------------------------------------
  observeEvent(input$btn_actualizar_test_desde_prod, {
    req(!ES_ENTORNO_PROD)
    
    existe_origen <- dir.exists(DIR_CONTEO_DRIVE_G) && file.exists(RUTA_CONTEO_HISTORICO_EXCEL)
    info_orig_txt <- if (existe_origen) {
      fi <- file.info(RUTA_CONTEO_HISTORICO_EXCEL)
      sprintf(
        "Modificado: %s · %s",
        format(fi$mtime, "%d/%m/%Y %H:%M"),
        formatear_tamano_archivo(fi$size)
      )
    } else {
      "No detectado en Unidad G: (verifica Google Drive Desktop)"
    }
    
    # Referencia rápida de fechas desde el RDS actual para mostrar contexto en las opciones
    hoy_lima <- as.Date(lubridate::now(tzone = "America/Lima"))
    fecha_def_corte <- hoy_lima - 2L
    fecha_max_corte <- hoy_lima
    etiqueta_dia_ant <- "Hasta el día anterior al último registrado"
    tryCatch({
      bd_ref <- isolate(rv_conteo_hist$bd_raw)
      if (!is.null(bd_ref) && nrow(bd_ref) > 0 && "Fecha" %in% names(bd_ref)) {
        f_v <- extraer_solo_fecha(bd_ref$Fecha)
        f_v <- f_v[!is.na(f_v)]
        if (length(f_v) > 0) {
          f_max <- max(f_v)
          f_prev_vec <- f_v[f_v < f_max]
          f_prev <- if (length(f_prev_vec) > 0) max(f_prev_vec) else (f_max - 1L)
          fecha_def_corte <- f_prev
          fecha_max_corte <- max(hoy_lima, f_max)
          dias_es <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
          nom_prev <- dias_es[lubridate::wday(f_prev, week_start = 1)]
          nom_max  <- dias_es[lubridate::wday(f_max, week_start = 1)]
          etiqueta_dia_ant <- sprintf(
            "Hasta el día anterior (%s %s · excluye %s %s)",
            nom_prev, format(f_prev, "%d/%m"), nom_max, format(f_max, "%d/%m")
          )
        }
      }
    }, error = function(e) NULL)
    fecha_def_iso <- format(fecha_def_corte, "%Y-%m-%d")
    fecha_max_iso <- format(fecha_max_corte, "%Y-%m-%d")
    
    showModal(modalDialog(
      title = tags$div(
        class = "ek-test-modal-head",
        tags$div(class = "ek-test-modal-title", "Actualizar entorno TEST desde Producción"),
        tags$div(class = "ek-test-modal-sub", "Clona la base de producción al entorno de pruebas sin alterar el archivo original.")
      ),
      size = "m",
      easyClose = TRUE,
      tags$div(
        class = "ek-test-modal-body",
        # 1. Tarjeta de origen y destino (Key-Value hairline list)
        tags$div(
          class = "ek-test-meta-card",
          tags$div(
            class = "ek-test-meta-row",
            tags$div(
              class = "ek-test-meta-key",
              tags$span("Fuente"),
              tags$span(class = "ek-test-pill-readonly", "Solo lectura")
            ),
            tags$div(
              class = "ek-test-meta-val",
              tags$code(class = "ek-test-code", "Conteo_de_Fruta_2026.xlsx"),
              tags$span(class = "ek-test-meta-hint", info_orig_txt)
            )
          ),
          tags$div(
            class = "ek-test-meta-row",
            tags$div(class = "ek-test-meta-key", tags$span("Excel destino")),
            tags$div(
              class = "ek-test-meta-val",
              tags$code(class = "ek-test-code", NOMBRE_EXCEL_ACTIVO)
            )
          ),
          tags$div(
            class = "ek-test-meta-row",
            tags$div(class = "ek-test-meta-key", tags$span("Espejo RDS")),
            tags$div(
              class = "ek-test-meta-val",
              tags$code(class = "ek-test-code", NOMBRE_RDS_ACTIVO),
              tags$span(class = "ek-test-meta-hint", "Local + Unidad G:")
            )
          )
        ),
        # 2. Selector de rango de datos
        if (existe_origen) {
          tags$div(
            class = "ek-test-range-section",
            tags$div(class = "ek-test-section-label", "Rango de datos a copiar"),
            tags$div(
              class = "ek-test-radio-group",
              radioButtons(
                inputId = "modo_corte_test_prod",
                label = NULL,
                choices = stats::setNames(
                  c("completo", "dia_anterior", "fecha_personalizada"),
                  c(
                    "Completo (todos los datos hasta el último día en producción)",
                    etiqueta_dia_ant,
                    "Hasta una fecha específica"
                  )
                ),
                selected = "completo",
                width = "100%"
              )
            ),
            conditionalPanel(
              condition = "input.modo_corte_test_prod == 'fecha_personalizada'",
              tags$div(
                class = "ek-test-date-reveal",
                tags$div(
                  class = "ek-test-date-row",
                  tags$label(
                    class = "ek-test-date-label",
                    `for` = "fecha_corte_test_prod_native",
                    "Incluir datos hasta (inclusive)"
                  ),
                  tags$div(
                    class = "ek-test-date-input-wrap",
                    tags$input(
                      id = "fecha_corte_test_prod_native",
                      type = "date",
                      class = "ek-test-native-date",
                      value = fecha_def_iso,
                      max = fecha_max_iso,
                      onclick = "if(this.showPicker){try{this.showPicker();}catch(e){}}",
                      onchange = "Shiny.setInputValue('fecha_corte_test_prod', this.value, {priority: 'event'});",
                      oninput = "Shiny.setInputValue('fecha_corte_test_prod', this.value, {priority: 'event'});"
                    )
                  )
                ),
                tags$script(HTML(sprintf(
                  "setTimeout(function(){ if(window.Shiny && Shiny.setInputValue){ Shiny.setInputValue('fecha_corte_test_prod', '%s'); } }, 40);",
                  fecha_def_iso
                )))
              )
            )
          )
        },
        # 3. Nota informativa / advertencia
        tags$div(
          class = if (existe_origen) "ek-test-callout is-info" else "ek-test-callout is-warn",
          tags$span(
            class = "ek-test-callout-icon",
            if (existe_origen) {
              HTML('<svg width="15" height="15" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M12 22s8-4 8-10V5l-8-3-8 3v7c0 6 8 10 8 10z"/><path d="m9 12 2 2 4-4"/></svg>')
            } else {
              HTML('<svg width="15" height="15" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="m21.73 18-8-14a2 2 0 0 0-3.48 0l-8 14A2 2 0 0 0 4 21h16a2 2 0 0 0 1.73-3Z"/><line x1="12" y1="9" x2="12" y2="13"/><line x1="12" y1="17" x2="12.01" y2="17"/></svg>')
            }
          ),
          tags$span(
            class = "ek-test-callout-text",
            if (existe_origen) {
              "Se copiará el archivo de producción sobre el entorno TEST y se regenerará el espejo RDS aplicando el corte elegido. El archivo original de producción nunca se modifica."
            } else {
              "No se encuentra Conteo_de_Fruta_2026.xlsx en la Unidad G:. Verifica que Google Drive esté montado antes de continuar."
            }
          )
        )
      ),
      footer = tagList(
        modalButton("Cancelar"),
        if (existe_origen) {
          actionButton(
            "btn_confirmar_actualizar_test",
            label = "Confirmar y Actualizar Test",
            class = "btn btn-success"
          )
        }
      )
    ))
  })
  
  observeEvent(input$btn_confirmar_actualizar_test, {
    req(!ES_ENTORNO_PROD)
    modo_sel  <- if (!is.null(input$modo_corte_test_prod)) input$modo_corte_test_prod else "completo"
    fecha_sel <- if (identical(modo_sel, "fecha_personalizada")) input$fecha_corte_test_prod else NULL
    
    session$sendCustomMessage("closeNativeModal", list())
    removeModal()
    
    paso_txt <- if (identical(modo_sel, "dia_anterior")) {
      sprintf("Clonando Conteo_de_Fruta_2026.xlsx → %s (excluyendo último día) y regenerando %s...", NOMBRE_EXCEL_ACTIVO, NOMBRE_RDS_ACTIVO)
    } else if (identical(modo_sel, "fecha_personalizada") && !is.null(fecha_sel) && nzchar(as.character(fecha_sel))) {
      sprintf("Clonando Conteo_de_Fruta_2026.xlsx → %s (hasta %s) y regenerando %s...", NOMBRE_EXCEL_ACTIVO, format(as.Date(fecha_sel), "%d/%m/%Y"), NOMBRE_RDS_ACTIVO)
    } else {
      sprintf("Clonando Conteo_de_Fruta_2026.xlsx → %s y regenerando %s...", NOMBRE_EXCEL_ACTIVO, NOMBRE_RDS_ACTIVO)
    }
    
    session$sendCustomMessage("setConsolidarLoadingState", list(
      loading = TRUE,
      title   = "Actualizando entorno TEST...",
      step    = paso_txt
    ))
    
    tryCatch({
      res_test <- refrescar_entorno_test_desde_produccion(
        access_token = rv_auth$access_token,
        modo_corte   = modo_sel,
        fecha_corte  = fecha_sel
      )
      if (!isTRUE(res_test$success)) {
        session$sendCustomMessage("closeNativeModal", list())
        session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
        session$sendCustomMessage("showSonnerToast", list(
          type = "error",
          title = "No se pudo actualizar Test",
          description = res_test$message
        ))
        return()
      }
      
      rv_conteo_hist$bd_raw      <- res_test$df_bd
      rv_conteo_hist$data        <- res_test$df_std
      rv_conteo_hist$ultima_sync <- Sys.time()
      rv$raw_data                <- NULL
      rv$bd_lote_activo          <- NULL
      rv$processed_data          <- NULL
      rv$lote_omitidos_n         <- 0L
      rv$fechas_ultimo_archivo   <- as.Date(character(0))
      rv$filename                <- NULL
      rv_consolidacion$df_lote_mapped <- NULL
      rv_consolidacion$excel_guardado <- FALSE
      rv_consolidacion$cambios_sin_volcar <- 0L
      rv_errores_originales(crear_registro_errores_vacio())
      guardar_registro_errores_rds(crear_registro_errores_vacio())
      actualizar_opciones_semanas()
      
      session$sendCustomMessage("closeNativeModal", list())
      session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
      session$sendCustomMessage("showSonnerToast", list(
        type = "success",
        title = "Entorno TEST actualizado",
        description = res_test$message
      ))
    }, error = function(e) {
      session$sendCustomMessage("closeNativeModal", list())
      session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
      session$sendCustomMessage("showSonnerToast", list(
        type = "error",
        title = "Error al actualizar Test",
        description = as.character(e$message)
      ))
    })
  })
  
  # ----------------------------------------------------------------------------
  # PANEL DE COMPARACIÓN TEST vs PRODUCCIÓN (CORREGIDO) — SOLO ENTORNO TEST
  # ----------------------------------------------------------------------------
  rv_prod_ref <- reactiveValues(
    bd_raw       = NULL,
    ultima_carga = NULL,
    error        = NULL,
    fecha_sel    = NULL,
    fuente_test  = "auto",
    subtab       = "diferencias"
  )
  
  cargar_prod_ref_comparacion <- function(forzar = FALSE) {
    if (isTRUE(ES_ENTORNO_PROD)) return(invisible(NULL))
    if (!isTRUE(forzar) && !is.null(rv_prod_ref$bd_raw) && nrow(rv_prod_ref$bd_raw) > 0) {
      return(invisible(rv_prod_ref$bd_raw))
    }
    if (!dir.exists(DIR_CONTEO_DRIVE_G) || !file.exists(RUTA_CONTEO_HISTORICO_EXCEL)) {
      rv_prod_ref$error <- "No se encuentra Conteo_de_Fruta_2026.xlsx en la Unidad G:. Verifica que Google Drive esté montado."
      return(invisible(NULL))
    }
    tryCatch({
      df_p <- leer_hoja_bd_desde_excel(RUTA_CONTEO_HISTORICO_EXCEL)
      rv_prod_ref$bd_raw       <- df_p
      rv_prod_ref$ultima_carga <- Sys.time()
      rv_prod_ref$error        <- NULL
      
      # Seleccionar fecha por defecto: si el usuario subió un archivo con fechas en Prod, usar esa; si no, la última fecha en Prod
      f_prod <- extraer_solo_fecha(df_p$Fecha)
      f_prod <- sort(unique(f_prod[!is.na(f_prod)]), decreasing = TRUE)
      if (length(f_prod) > 0) {
        f_arch <- isolate(rv$fechas_ultimo_archivo)
        f_match <- if (!is.null(f_arch) && length(f_arch) > 0) intersect(as.character(f_arch), as.character(f_prod)) else character(0)
        if (length(f_match) > 0) {
          rv_prod_ref$fecha_sel <- max(as.Date(f_match))
        } else if (is.null(rv_prod_ref$fecha_sel) || !(as.character(rv_prod_ref$fecha_sel) %in% as.character(f_prod))) {
          rv_prod_ref$fecha_sel <- f_prod[1]
        }
      }
      invisible(df_p)
    }, error = function(e) {
      rv_prod_ref$error <- paste("Error leyendo Conteo_de_Fruta_2026.xlsx:", e$message)
      invisible(NULL)
    })
  }
  
  # Auto-cargar Producción la primera vez que se abre la pestaña Comparar Prod
  observeEvent(rv$active_tab, {
    if (!ES_ENTORNO_PROD && identical(rv$active_tab, "comparar_prod")) {
      if (is.null(rv_prod_ref$bd_raw)) {
        cargar_prod_ref_comparacion(forzar = FALSE)
      }
    }
  })
  
  observeEvent(input$btn_recargar_prod_cmp, {
    req(!ES_ENTORNO_PROD)
    session$sendCustomMessage("setConsolidarLoadingState", list(
      loading = TRUE,
      title   = "Leyendo Producción...",
      step    = "Cargando Conteo_de_Fruta_2026.xlsx (solo lectura) para comparar..."
    ))
    cargar_prod_ref_comparacion(forzar = TRUE)
    session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
    if (is.null(rv_prod_ref$error)) {
      session$sendCustomMessage("showSonnerToast", list(
        type = "success",
        title = "Referencia actualizada",
        description = sprintf("Conteo_de_Fruta_2026.xlsx cargado (%s filas).", format(nrow(rv_prod_ref$bd_raw), big.mark = ","))
      ))
    } else {
      session$sendCustomMessage("showSonnerToast", list(
        type = "error",
        title = "Error al leer Producción",
        description = rv_prod_ref$error
      ))
    }
  })
  
  observeEvent(input$cmp_prod_fecha_sel, {
    req(input$cmp_prod_fecha_sel)
    f_in <- suppressWarnings(as.Date(input$cmp_prod_fecha_sel))
    if (!is.na(f_in)) rv_prod_ref$fecha_sel <- f_in
  })
  
  observeEvent(input$cmp_prod_fuente_test, {
    req(input$cmp_prod_fuente_test)
    rv_prod_ref$fuente_test <- input$cmp_prod_fuente_test
  })
  
  observeEvent(input$cmp_prod_subtab_sel, {
    req(input$cmp_prod_subtab_sel)
    rv_prod_ref$subtab <- input$cmp_prod_subtab_sel
  })
  
  datos_comparacion_prod <- reactive({
    if (isTRUE(ES_ENTORNO_PROD)) return(NULL)
    df_prod <- rv_prod_ref$bd_raw
    if (is.null(df_prod) || nrow(df_prod) == 0) return(NULL)
    
    f_sel <- rv_prod_ref$fecha_sel
    if (is.null(f_sel) || is.na(f_sel)) {
      f_v <- extraer_solo_fecha(df_prod$Fecha)
      f_v <- f_v[!is.na(f_v)]
      if (length(f_v) > 0) f_sel <- max(f_v)
    }
    
    fuente <- if (!is.null(rv_prod_ref$fuente_test)) rv_prod_ref$fuente_test else "auto"
    df_lote <- rv$bd_lote_activo
    df_hist <- rv_conteo_hist$bd_raw
    
    df_test_activo <- if (identical(fuente, "solo_subido")) {
      if (!is.null(df_lote) && nrow(df_lote) > 0) df_lote else tibble()
    } else if (identical(fuente, "solo_test_bd")) {
      if (!is.null(df_hist) && nrow(df_hist) > 0) df_hist else tibble()
    } else {
      # Automático: si hay filas subidas para la fecha seleccionada, usar el lote subido (con ediciones en vivo);
      # y si no, usar lo consolidado en BD TEST
      tiene_lote_fecha <- FALSE
      if (!is.null(df_lote) && nrow(df_lote) > 0 && !is.null(f_sel) && !is.na(f_sel)) {
        fl <- extraer_solo_fecha(df_lote$Fecha)
        tiene_lote_fecha <- any(!is.na(fl) & fl == as.Date(f_sel))
      }
      if (isTRUE(tiene_lote_fecha)) {
        df_lote
      } else if (!is.null(df_hist) && nrow(df_hist) > 0) {
        df_hist
      } else {
        tibble()
      }
    }
    
    res <- comparar_bd_test_vs_produccion(df_prod, df_test_activo, fecha_sel = f_sel)
    res$fecha_sel <- f_sel
    res$fuente_usada <- if (identical(fuente, "solo_subido")) {
      "Solo archivo subido"
    } else if (identical(fuente, "solo_test_bd")) {
      "Solo BD TEST guardada"
    } else {
      if (!is.null(df_lote) && nrow(df_lote) > 0 && !is.null(f_sel) && any(!is.na(extraer_solo_fecha(df_lote$Fecha)) & extraer_solo_fecha(df_lote$Fecha) == as.Date(f_sel))) {
        "Archivo subido (ediciones en vivo)"
      } else {
        "BD TEST guardada"
      }
    }
    res
  })
  
  output$ui_tab_comparar_badge <- renderUI({
    if (isTRUE(ES_ENTORNO_PROD)) return(NULL)
    res_c <- datos_comparacion_prod()
    if (is.null(res_c)) return(NULL)
    n_pen <- res_c$resumen$n_pendientes
    cls <- if (n_pen == 0L && res_c$resumen$n_prod > 0L) "ek-tab-badge is-ok" else if (n_pen > 0L) "ek-tab-badge is-warn" else "ek-tab-badge"
    tags$span(class = cls, format(n_pen, big.mark = ","))
  })
  
  output$tabla_comparar_prod <- renderDT({
    req(!ES_ENTORNO_PROD)
    res_c <- datos_comparacion_prod()
    req(!is.null(res_c))
    sub_t <- if (!is.null(rv_prod_ref$subtab)) rv_prod_ref$subtab else "diferencias"
    df_show <- if (identical(sub_t, "diferencias")) {
      res_c$df_diferencias
    } else if (identical(sub_t, "faltantes")) {
      res_c$df_faltantes
    } else if (identical(sub_t, "sobrantes")) {
      res_c$df_sobrantes
    } else {
      res_c$df_exactos
    }
    
    datatable(
      df_show,
      rownames = FALSE,
      class = "compact stripe hover",
      options = list(
        pageLength = 25,
        lengthMenu = c(15, 25, 50, 100),
        scrollX = TRUE,
        dom = "lftip",
        language = list(
          search = "Buscar:",
          lengthMenu = "Mostrar _MENU_ filas",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          infoEmpty = "Sin registros en esta categoría",
          emptyTable = "No hay registros en esta categoría",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
  }, server = FALSE)
  
  # ----------------------------------------------------------------------------
  # GESTIÓN DE CARGA DE ARCHIVO DE CONTEO
  # ----------------------------------------------------------------------------
  
  # Subida de archivo por fileInput (Dropzone o Examinar)
  observeEvent(input$archivo_excel, {
    req(input$archivo_excel)
    file_info <- input$archivo_excel
    procesar_archivo(path = file_info$datapath, filename = file_info$name, file_size = file_info$size, is_user_upload = TRUE)
  })
  
  # Carga de muestra local detectada
  observeEvent(input$btn_load_detected_sample, {
    sample_path <- detectar_excel_local()
    if (is.null(sample_path) || !file.exists(sample_path)) {
      session$sendCustomMessage("showSonnerToast", list(
        type = "error",
        title = "Archivo no encontrado",
        description = "No se detectó ningún archivo Excel en la carpeta local."
      ))
      return()
    }
    info <- file.info(sample_path)
    procesar_archivo(path = sample_path, filename = basename(sample_path), file_size = info$size, is_user_upload = FALSE)
  })
  
  procesar_archivo <- function(path, filename, file_size, is_user_upload = FALSE) {
    rv$is_loading <- TRUE
    rv$loading_step <- "Leyendo estructura del libro Excel..."
    
    session$sendCustomMessage("setUploadLoadingState", list(
      loading = TRUE,
      step = "Leyendo estructura del libro...",
      filename = filename
    ))
    
    tryCatch({
      sheets <- readxl::excel_sheets(path)
      rv$sheets <- sheets
      rv$path <- path
      rv$filename <- filename
      rv$file_size <- file_size
      
      selected_sheet <- sheets[1]
      rv$active_sheet <- selected_sheet
      
      rv$loading_step <- "Analizando estructura de columnas..."
      session$sendCustomMessage("setUploadLoadingState", list(
        loading = TRUE,
        step = "Analizando columnas y cabeceras...",
        filename = filename
      ))
      skip_val <- detectar_salto_encabezado(path, sheet = selected_sheet)
      rv$skip_rows <- skip_val
      
      rv$loading_step <- "Cargando celdas del archivo..."
      session$sendCustomMessage("setUploadLoadingState", list(
        loading = TRUE,
        step = "Cargando celdas del reporte...",
        filename = filename
      ))
      Sys.sleep(0.18)
      raw_df <- suppressMessages(readxl::read_excel(path, sheet = selected_sheet, skip = skip_val))
      names(raw_df) <- trimws(names(raw_df))
      rv$raw_data <- raw_df
      rv$filas_originales <- nrow(raw_df)
      
      rv$loading_step <- "Filtrando Flores y Fases..."
      session$sendCustomMessage("setUploadLoadingState", list(
        loading = TRUE,
        step = "Normalizando módulos y evaluaciones...",
        filename = filename
      ))
      Sys.sleep(0.18)
      bd_map_df <- mapear_reporte_a_bd_acp(raw_df)
      
      # Detectar semana y fechas del archivo original antes de filtrar omitidos
      sem_detectada_arch <- NA_integer_
      fechas_v_raw <- as.Date(character(0))
      if (nrow(bd_map_df) > 0 && "Fecha" %in% names(bd_map_df)) {
        fechas_d_raw <- extraer_solo_fecha(bd_map_df$Fecha)
        fechas_v_raw <- sort(unique(fechas_d_raw[!is.na(fechas_d_raw)]))
        if (length(fechas_v_raw) > 0) sem_detectada_arch <- isoweek(fechas_v_raw[1])
      }
      if (is_user_upload) {
        rv$fechas_ultimo_archivo <- fechas_v_raw
      }
      
      # Todo lo que ya está en el consolidado (RDS) se asume correcto: omitir coincidencias y conservar solo lo nuevo/diferente
      base_rds_comp <- if (!is.null(rv_conteo_hist$bd_raw) && is.data.frame(rv_conteo_hist$bd_raw) && nrow(rv_conteo_hist$bd_raw) > 0) {
        rv_conteo_hist$bd_raw
      } else NULL
      res_diff <- filtrar_lote_contra_consolidado(bd_map_df, base_rds_comp)
      rv$lote_omitidos_n <- res_diff$n_omitidas
      
      if (res_diff$n_diferentes == 0L && res_diff$n_omitidas > 0L) {
        rv$raw_data           <- NULL
        rv$bd_lote_activo     <- NULL
        rv$processed_data     <- NULL
        rv$validacion_alcance <- if (length(fechas_v_raw) > 0) "archivo" else "semana"
        rv$datos_alcance      <- "todo"
        rv_audit$alcance      <- if (length(fechas_v_raw) > 0) "archivo" else "todos"
        
        if (!is.null(rv_prog$data)) {
          actualizar_opciones_semanas(rv_prog$data)
        }
        if (is_user_upload && !is.na(sem_detectada_arch)) {
          updateSelectInput(session, "filtro_master_semana", selected = as.character(sem_detectada_arch))
        }
        
        rv$last_load_time <- Sys.time()
        rv$is_loading <- FALSE
        session$sendCustomMessage("setUploadLoadingState", list(loading = FALSE, step = "Listo", filename = filename))
        session$sendCustomMessage("collapseUploadCard", list(collapsed = TRUE))
        session$sendCustomMessage("showSonnerToast", list(
          type = "success",
          title = sprintf("Archivo ya consolidado (0 nuevos · %s omitidos)", format(res_diff$n_omitidas, big.mark = ",")),
          description = paste0(filename, " • Todos sus registros ya existen en la base consolidada y fueron omitidos.")
        ))
        return(invisible(NULL))
      }
      
      bd_lote_nuevo <- res_diff$df_diferentes
      rv$bd_lote_activo <- bd_lote_nuevo
      proc_df <- if (nrow(bd_lote_nuevo) > 0) normalizar_conteo_bd(bd_lote_nuevo) else aplicar_pipeline_conteo(raw_df)
      rv$processed_data <- proc_df
      rv$validacion_alcance <- "archivo"
      rv$datos_alcance <- "archivo"
      rv_audit$alcance <- "archivo"
      
      if (!is.null(rv_prog$data)) {
        actualizar_opciones_semanas(rv_prog$data)
      }
      
      # Si el usuario subió explícitamente un archivo, cambiar a la semana de ese archivo
      if (is_user_upload && !is.na(sem_detectada_arch)) {
        updateSelectInput(session, "filtro_master_semana", selected = as.character(sem_detectada_arch))
      }
      
      rv$last_load_time <- Sys.time()
      rv$is_loading <- FALSE
      
      session$sendCustomMessage("setUploadLoadingState", list(
        loading = FALSE,
        step = "Listo",
        filename = filename
      ))
      
      # Auto-minimizar la tarjeta de carga para posicionar los filtros arriba
      session$sendCustomMessage("collapseUploadCard", list(collapsed = TRUE))
      
      toast_titulo <- if (res_diff$n_omitidas > 0L) {
        sprintf("%s registros nuevos/diferentes (%s ya consolidados omitidos)",
                format(nrow(proc_df), big.mark = ","), format(res_diff$n_omitidas, big.mark = ","))
      } else {
        "Datos procesados con éxito"
      }
      toast_desc <- if (res_diff$n_omitidas > 0L) {
        paste0(filename, " • Se omitieron ", format(res_diff$n_omitidas, big.mark = ","),
               " filas ya consolidadas; solo se muestran las ", format(nrow(proc_df), big.mark = ","), " diferentes.")
      } else {
        paste0(filename, " • ", format(nrow(proc_df), big.mark = ","), " registros listos para validar.")
      }
      session$sendCustomMessage("showSonnerToast", list(
        type = "success",
        title = toast_titulo,
        description = toast_desc
      ))
    }, error = function(e) {
      rv$is_loading <- FALSE
      session$sendCustomMessage("setUploadLoadingState", list(
        loading = FALSE,
        step = "Error",
        filename = filename
      ))
      session$sendCustomMessage("showSonnerToast", list(
        type = "error",
        title = "Error al procesar archivo",
        description = as.character(e$message)
      ))
    })
  }
  
  # ----------------------------------------------------------------------------
  # SEMANA ACTIVA & AUDITORÍA
  # ----------------------------------------------------------------------------
  semana_eval_activa <- reactive({
    req(input$filtro_master_semana)
    if (input$filtro_master_semana == "todas") {
      return(semana_actual_onedrive())
    }
    as.integer(input$filtro_master_semana)
  })

  # Programación completa de la semana evaluada (sin recorte de hora, para cruces de Fuera de Fecha y Día Futuro)
  programacion_semana_completa <- reactive({
    req(rv_prog$data)
    df_prog_all <- rv_prog$data
    sem_eval <- semana_eval_activa()
    
    df_prog <- df_prog_all %>%
      filter(Semana_Num == sem_eval, Labor %in% c("Conteo de Flores", "Conteo de Fases"))
    
    lunes_sem <- calcular_lunes_semana(sem_eval)
    d_nums <- map_dia_a_num(df_prog$Dia_Programado)
    
    if (all(is.na(df_prog$Fecha_Programada))) {
      df_prog$Fecha_Programada <- if_else(!is.na(d_nums), lunes_sem + (d_nums - 1L), lunes_sem)
    }
    
    df_prog %>%
      mutate(
        Modulo = as.character(Modulo),
        Turno_num = suppressWarnings(as.numeric(Turno)),
        Valvula_num = suppressWarnings(as.numeric(Valvula)),
        Variedad = trimws(as.character(Variedad)),
        DNI_str = trimws(as.character(DNI_o_Codigo)),
        Tiene_Equipo = if ("Tiene_Equipo" %in% names(df_prog)) coalesce(Tiene_Equipo, FALSE) else FALSE,
        Equipo = if ("Equipo" %in% names(df_prog)) coalesce(Equipo, "No") else "No",
        Puntos_Programados = if ("Puntos_Programados" %in% names(df_prog)) coalesce(as.integer(Puntos_Programados), 2L) else 2L,
        Muestras_Programadas = if ("Muestras_Programadas" %in% names(df_prog)) as.integer(Muestras_Programadas) else NA_integer_,
        Muestra_Programada = if ("Muestra_Programada" %in% names(df_prog)) coalesce(as.character(Muestra_Programada), paste0(Puntos_Programados, " pts")) else paste0(Puntos_Programados, " pts")
      )
  })

  # Programación recortada hasta hoy (o hora de cierre) por regla ACP para la semana evaluada
  programacion_semana_eval <- reactive({
    df_prog <- programacion_semana_completa()
    if (nrow(df_prog) == 0) return(df_prog)
    sem_eval <- semana_eval_activa()
    
    ahora_lima <- lubridate::now(tzone = "America/Lima")
    hoy_lima <- as.Date(ahora_lima, tz = "America/Lima")
    sem_actual_lima <- lubridate::isoweek(hoy_lima)
    wday_hoy <- lubridate::wday(hoy_lima, week_start = 1)
    hora_min <- lubridate::hour(ahora_lima) * 60 + lubridate::minute(ahora_lima)
    d_nums <- map_dia_a_num(df_prog$Dia_Programado)
    
    # Regla ACP de corte horario para Faltantes:
    # - Días anteriores (< hoy): siempre vencidos y auditables
    # - Día de hoy: solo vencido después de las 5:30 PM (Con Equipo) o 6:30 PM (Sin Equipo)
    if (sem_eval == sem_actual_lima) {
      tiene_fechas <- "Fecha_Programada" %in% names(df_prog) && any(!is.na(df_prog$Fecha_Programada))
      tiene_eq_vec <- if ("Tiene_Equipo" %in% names(df_prog)) coalesce(df_prog$Tiene_Equipo, FALSE) else FALSE
      es_pasada_limite <- if_else(tiene_eq_vec, hora_min >= (17 * 60 + 30), hora_min >= (18 * 60 + 30))
      
      es_auditable <- if (tiene_fechas) {
        (!is.na(df_prog$Fecha_Programada) & df_prog$Fecha_Programada < hoy_lima) |
        (!is.na(df_prog$Fecha_Programada) & df_prog$Fecha_Programada == hoy_lima & es_pasada_limite) |
        (is.na(df_prog$Fecha_Programada) & ((d_nums < wday_hoy) | (d_nums == wday_hoy & es_pasada_limite)))
      } else {
        (d_nums < wday_hoy) | (d_nums == wday_hoy & es_pasada_limite)
      }
      df_prog <- df_prog[which(es_auditable), , drop = FALSE]
    }
    
    df_prog
  })

  # ----------------------------------------------------------------------------
  # DATASET 1: DATOS FILTRADOS (CONTEO HISTÓRICO & SEMANAL)
  # ----------------------------------------------------------------------------
  aplicar_filtros_master_conteo <- function(df) {
    if (is.null(df) || nrow(df) == 0) return(df)
    col_eval_date <- if ("Fecha de Evaluación" %in% names(df)) "Fecha de Evaluación" else names(df)[grepl("^fecha.*eval", names(df), ignore.case = TRUE)][1]
    f_eval_d <- if (!is.na(col_eval_date)) extraer_solo_fecha(df[[col_eval_date]]) else as.Date(character(nrow(df)))
    
    # 1. Filtro Maestro: Semana
    if (!is.null(input$filtro_master_semana) && nzchar(input$filtro_master_semana) && input$filtro_master_semana != "todas") {
      sem_sel <- as.integer(input$filtro_master_semana)
      if ("Semana_Num" %in% names(df)) {
        valid_rows <- which(df$Semana_Num == sem_sel)
      } else {
        valid_rows <- which(!is.na(f_eval_d) & lubridate::isoweek(f_eval_d) == sem_sel)
      }
      df <- df[valid_rows, , drop = FALSE]
      f_eval_d <- f_eval_d[valid_rows]
    }
    
    # 2. Filtro Maestro: Día de Asignación / Evaluación
    if (!is.null(input$filtro_master_dia) && nzchar(input$filtro_master_dia)) {
      dia_num <- map_dia_a_num(input$filtro_master_dia)
      valid_rows <- which(!is.na(f_eval_d) & lubridate::wday(f_eval_d, week_start = 1) == dia_num)
      df <- df[valid_rows, , drop = FALSE]
      f_eval_d <- f_eval_d[valid_rows]
    }
    
    # 3. Filtro Maestro: Módulo Disgregado, Turno y Válvula
    col_mod <- if ("Modulo" %in% names(df)) "Modulo" else names(df)[grepl("^modul", names(df), ignore.case = TRUE)][1]
    if (!is.na(col_mod) && !is.null(input$filtro_master_modulo) && nzchar(input$filtro_master_modulo)) {
      df <- df[which(as.character(df[[col_mod]]) == input$filtro_master_modulo), , drop = FALSE]
    }
    col_tur <- if ("Turno" %in% names(df)) "Turno" else names(df)[grepl("^turn", names(df), ignore.case = TRUE)][1]
    if (!is.na(col_tur) && !is.null(input$filtro_master_turno) && nzchar(input$filtro_master_turno)) {
      df <- df[which(sub("\\.0+$", "", trimws(as.character(df[[col_tur]]))) == input$filtro_master_turno), , drop = FALSE]
    }
    col_valv <- if ("Valvula" %in% names(df)) "Valvula" else names(df)[grepl("^v[aá]lv", names(df), ignore.case = TRUE)][1]
    if (!is.na(col_valv) && !is.null(input$filtro_master_valvula) && nzchar(input$filtro_master_valvula)) {
      df <- df[which(sub("\\.0+$", "", trimws(as.character(df[[col_valv]]))) == input$filtro_master_valvula), , drop = FALSE]
    }
    
    # 4. Filtro Maestro: Labor / Evaluación
    if (!is.null(input$filtro_master_labor) && nzchar(input$filtro_master_labor)) {
      lab_sel <- input$filtro_master_labor
      col_lab <- if ("Evaluación" %in% names(df)) "Evaluación" else names(df)[grepl("^evalua|labor", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
      if (!is.na(col_lab)) {
        col_vals <- trimws(as.character(df[[col_lab]]))
        df <- df[which(col_vals == lab_sel), , drop = FALSE]
      }
    }
    
    # 5. Filtro Maestro: Evaluador / DNI
    col_nom <- if ("Nombres" %in% names(df)) "Nombres" else names(df)[grepl("^nom", names(df), ignore.case = TRUE)][1]
    col_dni <- if ("DNI" %in% names(df)) "DNI" else names(df)[grepl("^dni", names(df), ignore.case = TRUE)][1]
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val <- input$filtro_master_trabajador
      es_match <- (as.character(df[[col_nom]]) == val) | (as.character(df[[col_dni]]) == val)
      df <- df[which(es_match), , drop = FALSE]
    }
    
    df
  }
  
  datos_filtrados <- reactive({
    req(conteo_consolidado_activo())
    aplicar_filtros_master_conteo(conteo_consolidado_activo())
  })
  
  es_datos_archivo_activo <- reactive({
    identical(rv$datos_alcance, "archivo") && !is.null(rv$processed_data) && nrow(rv$processed_data) > 0
  })
  
  datos_tabla_datos <- reactive({
    req(conteo_consolidado_activo())
    base_df <- if (es_datos_archivo_activo()) rv$processed_data else conteo_consolidado_activo()
    aplicar_filtros_master_conteo(base_df)
  })
  
  # ----------------------------------------------------------------------------
  # DATASET 2: FUERA DE FECHA (REGLA ACP CONDICIONAL: 5:30 PM CON EQUIPO / 6:30 PM SIN EQUIPO + DÍA FUTURO)
  # ----------------------------------------------------------------------------
  datos_fuera_fecha <- reactive({
    req(conteo_consolidado_activo(), rv_prog$data)
    df_c <- conteo_consolidado_activo()
    df_p <- programacion_semana_completa()
    m_dni <- master_dni_universe()
    
    empty_ff <- tibble(
      `DNI Responsable` = character(0),
      `Responsable (Evaluador)` = character(0),
      `Equipo` = character(0),
      `Trabajador Programado` = character(0),
      `Líder Módulo` = character(0),
      `Día Programado` = character(0),
      `Fecha Programada` = character(0),
      Módulo = character(0),
      Turno = numeric(0),
      Válvula = numeric(0),
      Variedad = character(0),
      Punto = integer(0),
      Labor = character(0),
      `Fecha Evaluación` = character(0),
      `Fecha y Hora Registro` = character(0),
      `Fecha y Hora Subida` = character(0),
      `Límite Subida` = character(0),
      `Retraso` = character(0),
      `Motivo Fuera de Fecha` = character(0)
    )
    
    if (nrow(df_c) == 0 || nrow(df_p) == 0) return(empty_ff)
    
    col_eval <- names(df_c)[grepl("^fecha.*eval", names(df_c), ignore.case = TRUE)][1]
    col_reg  <- names(df_c)[grepl("^fecha.*reg", names(df_c), ignore.case = TRUE)][1]
    col_sub  <- names(df_c)[grepl("^fecha.*sub", names(df_c), ignore.case = TRUE)][1]
    col_dni  <- names(df_c)[grepl("^dni", names(df_c), ignore.case = TRUE)][1]
    col_nom  <- names(df_c)[grepl("^nom", names(df_c), ignore.case = TRUE)][1]
    col_mod  <- names(df_c)[grepl("^modul", names(df_c), ignore.case = TRUE)][1]
    col_tur  <- names(df_c)[grepl("^turno", names(df_c), ignore.case = TRUE)][1]
    col_val  <- names(df_c)[grepl("^valv", names(df_c), ignore.case = TRUE)][1]
    col_pto  <- names(df_c)[grepl("^punto", names(df_c), ignore.case = TRUE)][1]
    col_lab  <- names(df_c)[grepl("^evalua", names(df_c), ignore.case = TRUE)][1]
    
    sem_eval   <- semana_eval_activa()
    hoy_lima   <- as.Date(lubridate::now(tzone = "America/Lima"), tz = "America/Lima")
    sem_hoy    <- as.integer(lubridate::isoweek(hoy_lima))
    wday_hoy   <- as.integer(lubridate::wday(hoy_lima, week_start = 1))
    dias_esp   <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
    dia_hoy_lbl <- dias_esp[pmin(pmax(wday_hoy, 1L), 7L)]
    
    df_c_prep <- df_c %>%
      mutate(
        Modulo_chr = as.character(.data[[col_mod]]),
        Turno_num = suppressWarnings(as.numeric(.data[[col_tur]])),
        Valvula_num = suppressWarnings(as.numeric(.data[[col_val]])),
        Variedad_chr = if ("Variedad" %in% names(df_c)) trimws(as.character(Variedad)) else "",
        Punto_num = if (!is.na(col_pto)) suppressWarnings(as.integer(.data[[col_pto]])) else 1L,
        Labor_chr = as.character(.data[[col_lab]]),
        DNI_chr = trimws(as.character(.data[[col_dni]])),
        Nombre_chr = trimws(as.character(.data[[col_nom]])),
        Fecha_Eval_txt = as.character(.data[[col_eval]]),
        Fecha_Reg_txt  = if (!is.na(col_reg)) as.character(.data[[col_reg]]) else "",
        Fecha_Sub_txt  = as.character(.data[[col_sub]]),
        f_eval_d = extraer_solo_fecha(.data[[col_eval]]),
        f_sub_dt = parsear_fecha_hora_subida(.data[[col_sub]])
      )
    
    # Filtrar conteo estrictamente a la semana evaluada
    if (!is.null(sem_eval)) {
      if ("Semana_Num" %in% names(df_c_prep)) {
        df_c_prep <- df_c_prep %>% filter(Semana_Num == sem_eval)
      } else {
        df_c_prep <- df_c_prep %>% filter(!is.na(f_eval_d) & lubridate::isoweek(f_eval_d) == sem_eval)
      }
    }
    
    if (nrow(df_c_prep) == 0) return(empty_ff)
    
    # Cruzar con la programación completa de la semana (incluyendo días futuros como Viernes)
    df_cruce <- df_c_prep %>%
      inner_join(
        df_p %>% select(
          Modulo, Turno_num, Valvula_num, Variedad, Labor, 
          Dia_Programado, Fecha_Programada, 
          Trabajador_Programado = Trabajador, 
          DNI_Programado = DNI_str,
          Lider_Modulo,
          Tiene_Equipo_Prog = Tiene_Equipo,
          Equipo_Prog = Equipo
        ),
        by = c("Modulo_chr" = "Modulo", "Turno_num" = "Turno_num", "Valvula_num" = "Valvula_num", "Variedad_chr" = "Variedad", "Labor_chr" = "Labor")
      )
    
    if (nrow(df_cruce) == 0) return(empty_ff)
    
    # Asignar estado de Equipo: prioridad por evaluador que subió (DNI_chr), fallback a programado
    if (!is.null(m_dni) && nrow(m_dni) > 0) {
      m_lookup <- m_dni %>% select(DNI, Tiene_Equipo_M = Tiene_Equipo, Equipo_M = Equipo)
      df_cruce <- df_cruce %>%
        left_join(m_lookup, by = c("DNI_chr" = "DNI")) %>%
        mutate(
          Tiene_Equipo = coalesce(Tiene_Equipo_M, Tiene_Equipo_Prog, FALSE),
          Equipo = coalesce(Equipo_M, Equipo_Prog, "No")
        )
    } else {
      df_cruce <- df_cruce %>%
        mutate(
          Tiene_Equipo = coalesce(Tiene_Equipo_Prog, FALSE),
          Equipo = coalesce(Equipo_Prog, "No")
        )
    }
    
    # Detectar si cada válvula/variedad/labor ya fue ejecutada en su día programado (en el lote actual o en el histórico de la semana)
    claves_dia_prog_ok <- df_cruce %>%
      filter(!is.na(f_eval_d) & !is.na(Fecha_Programada) & f_eval_d == Fecha_Programada) %>%
      transmute(.k = paste(Modulo_chr, Turno_num, Valvula_num, toupper(Variedad_chr), Labor_chr, sep = "|")) %>%
      pull(.k) %>%
      unique()
    
    df_hist_ff <- rv_conteo_hist$data
    if (!is.null(df_hist_ff) && nrow(df_hist_ff) > 0 && !is.null(sem_eval)) {
      df_h_sem <- if ("Semana_Num" %in% names(df_hist_ff)) df_hist_ff %>% filter(Semana_Num == sem_eval) else tibble()
      if (nrow(df_h_sem) > 0) {
        h_ev_col <- names(df_h_sem)[grepl("^fecha.*eval", names(df_h_sem), ignore.case = TRUE)][1]
        h_lb_col <- names(df_h_sem)[grepl("^evalua", names(df_h_sem), ignore.case = TRUE)][1]
        if (!is.na(h_ev_col) && !is.na(h_lb_col)) {
          claves_hist_ok <- df_h_sem %>%
            transmute(
              Modulo = as.character(Modulo),
              Turno_num = suppressWarnings(as.numeric(Turno)),
              Valvula_num = suppressWarnings(as.numeric(Valvula)),
              Variedad_u = toupper(trimws(as.character(Variedad))),
              Labor = as.character(.data[[h_lb_col]]),
              f_h = extraer_solo_fecha(.data[[h_ev_col]])
            ) %>%
            inner_join(
              df_p %>% distinct(Modulo, Turno_num, Valvula_num, Variedad_u = toupper(trimws(Variedad)), Labor, Fecha_Programada),
              by = c("Modulo", "Turno_num", "Valvula_num", "Variedad_u", "Labor")
            ) %>%
            filter(!is.na(f_h) & !is.na(Fecha_Programada) & f_h == Fecha_Programada) %>%
            transmute(.k = paste(Modulo, Turno_num, Valvula_num, Variedad_u, Labor, sep = "|")) %>%
            pull(.k) %>%
            unique()
          claves_dia_prog_ok <- unique(c(claves_dia_prog_ok, claves_hist_ok))
        }
      }
    }
    
    # Regla ACP condicional + Validación de día posterior a hoy (ej. Viernes cuando hoy es Jueves):
    df_cruce <- df_cruce %>%
      mutate(
        .k_mtv          = paste(Modulo_chr, Turno_num, Valvula_num, toupper(Variedad_chr), Labor_chr, sep = "|"),
        ya_ejec_en_dia  = (.k_mtv %in% claves_dia_prog_ok),
        wday_eval       = suppressWarnings(as.integer(lubridate::wday(f_eval_d, week_start = 1))),
        dia_eval_lbl    = ifelse(!is.na(wday_eval) & wday_eval >= 1L & wday_eval <= 7L, dias_esp[wday_eval], ""),
        wday_prog       = map_dia_a_num(Dia_Programado),
        es_dia_futuro   = (!is.na(f_eval_d) & f_eval_d > hoy_lima) |
                          (!is.na(Fecha_Programada) & Fecha_Programada > hoy_lima) |
                          (is.na(Fecha_Programada) & !is.null(sem_eval) & sem_eval == sem_hoy & !is.na(wday_prog) & wday_prog > wday_hoy),
        hora_limite_str = if_else(Tiene_Equipo, "17:30:00", "18:30:00"),
        hora_label      = if_else(Tiene_Equipo, "5:30 PM (Con equipo)", "6:30 PM (Sin equipo)"),
        deadline_prog   = as.POSIXct(paste(as.character(Fecha_Programada), hora_limite_str), tz = "America/Lima"),
        es_tarde        = !is.na(f_sub_dt) & !is.na(deadline_prog) & (f_sub_dt > deadline_prog),
        es_reeval_otro  = !is.na(f_eval_d) & !is.na(Fecha_Programada) & (f_eval_d != Fecha_Programada) & ya_ejec_en_dia,
        es_fuera_fecha  = es_dia_futuro | es_tarde | (!is.na(f_eval_d) & !is.na(Fecha_Programada) & f_eval_d > Fecha_Programada) | es_reeval_otro,
        mins_retraso    = as.numeric(difftime(f_sub_dt, deadline_prog, units = "mins")),
        retraso_fmt     = case_when(
          is.na(mins_retraso) | mins_retraso <= 0 ~ "",
          mins_retraso < 60 ~ paste0("+", pmax(1L, as.integer(round(mins_retraso))), " min"),
          TRUE ~ sprintf("+%dh %02dm", as.integer(floor(mins_retraso / 60)), as.integer(round(mins_retraso %% 60)))
        ),
        retraso_txt     = case_when(
          es_dia_futuro ~ "Día futuro",
          es_reeval_otro ~ "Reevaluado",
          nzchar(retraso_fmt) ~ retraso_fmt,
          TRUE ~ "Fuera de día"
        ),
        motivo = case_when(
          es_dia_futuro ~ sprintf("Error día futuro: Programado/evaluado en %s (solo permitido hasta hoy %s)", coalesce(Dia_Programado, dia_eval_lbl), dia_hoy_lbl),
          es_reeval_otro ~ paste0("Posible error de digitación: ya ejecutado el ", Dia_Programado, " y reevaluado el ", dia_eval_lbl, " (bloquea consolidación)"),
          f_eval_d > Fecha_Programada ~ paste0("Evaluado fuera de día programado (Prog: ", Dia_Programado, ", Eval: ", dia_eval_lbl, ")"),
          as.Date(f_sub_dt, tz = "America/Lima") > Fecha_Programada ~ paste0("Subido día posterior al programado (", retraso_fmt, ")"),
          f_sub_dt > deadline_prog ~ paste0("Subido después de las ", hora_label, " (", retraso_fmt, ")"),
          TRUE ~ "A tiempo"
        )
      )
    
    df_ff <- df_cruce %>% filter(es_fuera_fecha)
    if (nrow(df_ff) == 0) return(empty_ff)
    
    res <- df_ff %>%
      transmute(
        `DNI Responsable` = DNI_chr,
        `Responsable (Evaluador)` = Nombre_chr,
        `Equipo` = if_else(Tiene_Equipo, "Sí (17:30)", "No (18:30)"),
        `Trabajador Programado` = coalesce(Trabajador_Programado, "No asignado"),
        `Líder Módulo` = coalesce(Lider_Modulo, "No asignado"),
        `Día Programado` = Dia_Programado,
        `Fecha Programada` = as.character(Fecha_Programada),
        Módulo = Modulo_chr,
        Turno = Turno_num,
        Válvula = Valvula_num,
        Variedad = Variedad_chr,
        Punto = Punto_num,
        Labor = Labor_chr,
        `Fecha Evaluación` = Fecha_Eval_txt,
        `Fecha y Hora Registro` = Fecha_Reg_txt,
        `Fecha y Hora Subida` = Fecha_Sub_txt,
        `Límite Subida` = format(deadline_prog, "%d/%m/%Y %H:%M"),
        `Retraso` = retraso_txt,
        `Motivo Fuera de Fecha` = motivo
      )
    
    # Aplicar filtros maestros adicionales
    if (!is.null(input$filtro_master_dia) && nzchar(input$filtro_master_dia)) {
      res <- res %>% filter(`Día Programado` == input$filtro_master_dia)
    }
    if (!is.null(input$filtro_master_modulo) && nzchar(input$filtro_master_modulo)) {
      res <- res %>% filter(Módulo == input$filtro_master_modulo)
    }
    if (!is.null(input$filtro_master_turno) && nzchar(input$filtro_master_turno) && "Turno" %in% names(res)) {
      res <- res %>% filter(sub("\\.0+$", "", trimws(as.character(Turno))) == input$filtro_master_turno)
    }
    if (!is.null(input$filtro_master_valvula) && nzchar(input$filtro_master_valvula) && "Válvula" %in% names(res)) {
      res <- res %>% filter(sub("\\.0+$", "", trimws(as.character(`Válvula`))) == input$filtro_master_valvula)
    }
    if (!is.null(input$filtro_master_labor) && nzchar(input$filtro_master_labor)) {
      res <- res %>% filter(Labor == input$filtro_master_labor)
    }
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val <- input$filtro_master_trabajador
      res <- res %>% filter(`Responsable (Evaluador)` == val | `Trabajador Programado` == val | `DNI Responsable` == val)
    }
    
    # Respetar conmutador Día subido vs Semana completa
    if (isTRUE(es_alcance_archivo_activo())) {
      fechas_f <- fechas_archivo_subido()
      if (length(fechas_f) > 0 && nrow(res) > 0) {
        f_ev_r <- extraer_solo_fecha(res$`Fecha Evaluación`)
        f_pr_r <- extraer_solo_fecha(res$`Fecha Programada`)
        f_ref_r <- coalesce(f_ev_r, f_pr_r)
        res <- res[!is.na(f_ref_r) & (f_ref_r %in% as.Date(fechas_f)), , drop = FALSE]
      }
    }
    
    res
  })
  
  # ----------------------------------------------------------------------------
  # DATASET 3: FALTANTE (NO EJECUTADO / INCOMPLETO) Y SOBRANTE (> PROGRAMADO)
  # ----------------------------------------------------------------------------
  construir_cruce_cumplimiento <- function(df_p) {
    req(conteo_consolidado_activo(), rv_prog$data)
    df_c <- conteo_consolidado_activo()
    if (is.null(df_p) || nrow(df_p) == 0) return(tibble())
    
    col_eval <- names(df_c)[grepl("^fecha.*eval", names(df_c), ignore.case = TRUE)][1]
    col_mod  <- names(df_c)[grepl("^modul", names(df_c), ignore.case = TRUE)][1]
    col_tur  <- names(df_c)[grepl("^turno", names(df_c), ignore.case = TRUE)][1]
    col_val  <- names(df_c)[grepl("^valv", names(df_c), ignore.case = TRUE)][1]
    col_lab  <- names(df_c)[grepl("^evalua", names(df_c), ignore.case = TRUE)][1]
    col_pto  <- names(df_c)[grepl("^punto", names(df_c), ignore.case = TRUE)]
    
    sem_eval <- semana_eval_activa()
    
    # Filtrar conteo ejecutado a la misma semana evaluada
    df_c_sem <- df_c
    if (!is.null(sem_eval)) {
      if ("Semana_Num" %in% names(df_c)) {
        df_c_sem <- df_c %>% filter(Semana_Num == sem_eval)
      } else if (!is.na(col_eval)) {
        fechas_c <- extraer_solo_fecha(df_c[[col_eval]])
        df_c_sem <- df_c[which(!is.na(fechas_c) & lubridate::isoweek(fechas_c) == sem_eval), , drop = FALSE]
      }
    }
    
    conteo_ejec <- df_c_sem %>%
      group_by(
        Modulo = as.character(.data[[col_mod]]),
        Turno_num = suppressWarnings(as.numeric(.data[[col_tur]])),
        Valvula_num = suppressWarnings(as.numeric(.data[[col_val]])),
        Variedad = if ("Variedad" %in% names(df_c_sem)) trimws(as.character(Variedad)) else "",
        Labor = as.character(.data[[col_lab]])
      ) %>%
      summarise(
        n_puntos = if (length(col_pto) > 0) n_distinct(.data[[col_pto[1]]]) else 1L,
        n_registros = n(),
        puntos_str = if (length(col_pto) > 0) paste(sort(unique(.data[[col_pto[1]]])), collapse = ", ") else "1",
        puntos_todos_str = if (length(col_pto) > 0) paste(sort(.data[[col_pto[1]]]), collapse = ", ") else "1",
        evaluador_dni = if ("DNI" %in% names(df_c_sem)) first(as.character(DNI)) else "",
        evaluador_nombre = if ("Nombres" %in% names(df_c_sem)) first(as.character(Nombres)) else "",
        evaluadores_reg = if ("Nombres" %in% names(df_c_sem)) paste(unique(na.omit(trimws(as.character(Nombres)))), collapse = " | ") else "",
        .groups = "drop"
      )
    
    prog_esp <- df_p %>%
      distinct(Modulo, Turno_num, Valvula_num, Variedad, Labor, Puntos_Programados, Muestra_Programada, DNI_str, Trabajador, Equipo, Lider_Modulo, Dia_Programado, Fecha_Programada)
    
    cruce <- prog_esp %>%
      left_join(conteo_ejec, by = c("Modulo", "Turno_num", "Valvula_num", "Variedad", "Labor")) %>%
      mutate(
        pts_esp = coalesce(as.integer(Puntos_Programados), 2L),
        pts_esp_str = vapply(pts_esp, function(k) paste(seq_len(max(1L, k)), collapse = ", "), character(1)),
        es_no_ejecutado = is.na(n_puntos),
        es_incompleto = !is.na(n_puntos) & (n_puntos < pts_esp),
        es_sobrante   = !is.na(n_registros) & (n_registros > pts_esp),
        es_desorden   = !is.na(n_puntos) & (n_puntos == pts_esp) & (puntos_str != pts_esp_str)
      )
    
    # Aplicar filtros maestros adicionales
    if (!is.null(input$filtro_master_dia) && nzchar(input$filtro_master_dia)) {
      cruce <- cruce %>% filter(Dia_Programado == input$filtro_master_dia)
    }
    if (!is.null(input$filtro_master_modulo) && nzchar(input$filtro_master_modulo)) {
      cruce <- cruce %>% filter(Modulo == input$filtro_master_modulo)
    }
    if (!is.null(input$filtro_master_labor) && nzchar(input$filtro_master_labor)) {
      cruce <- cruce %>% filter(Labor == input$filtro_master_labor)
    }
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val <- input$filtro_master_trabajador
      cruce <- cruce %>% filter(Trabajador == val | DNI_str == val)
    }
    
    cruce
  }
  
  cruce_cumplimiento_puntos <- reactive({
    construir_cruce_cumplimiento(programacion_semana_eval())
  })
  
  cruce_cumplimiento_sobrantes <- reactive({
    df_p_all <- programacion_semana_completa()
    if (is.null(df_p_all) || nrow(df_p_all) == 0) return(tibble())
    hoy_lima <- as.Date(lubridate::now(tzone = "America/Lima"), tz = "America/Lima")
    sem_hoy  <- as.integer(lubridate::isoweek(hoy_lima))
    sem_eval <- semana_eval_activa()
    df_p_hoy <- if (!is.null(sem_eval) && identical(as.integer(sem_eval), sem_hoy)) {
      df_p_all %>% filter(is.na(Fecha_Programada) | as.Date(Fecha_Programada) <= hoy_lima)
    } else {
      df_p_all
    }
    construir_cruce_cumplimiento(df_p_hoy)
  })
  
  datos_faltante <- reactive({
    cruce <- cruce_cumplimiento_puntos()
    
    empty_faltante <- tibble(
      `DNI Responsable` = character(0),
      `Responsable Programado` = character(0),
      `Equipo` = character(0),
      `Líder Módulo` = character(0),
      `Día Programado` = character(0),
      `Fecha Programada` = character(0),
      Módulo = character(0),
      Turno = numeric(0),
      Válvula = numeric(0),
      Variedad = character(0),
      `Labor Programada` = character(0),
      `Muestra Programada` = character(0),
      `Tipo de Faltante` = character(0),
      `Puntos Ejecutados` = integer(0)
    )
    
    if (nrow(cruce) == 0) return(empty_faltante)
    
    sub <- cruce %>%
      filter(es_no_ejecutado | es_incompleto | es_desorden) %>%
      mutate(
        Tipo_Faltante = case_when(
          es_no_ejecutado ~ "Programado y No Ejecutado (0% Realizado)",
          es_incompleto   ~ paste0("Incompleto (", n_puntos, " de ", pts_esp, ifelse(pts_esp == 1L, " punto)", " puntos)")),
          es_desorden     ~ paste0("Puntos fuera de secuencia (", puntos_str, " vs ", pts_esp_str, ")"),
          TRUE            ~ "Faltante"
        )
      )
    
    if (nrow(sub) == 0) return(empty_faltante)
    
    sub %>%
      transmute(
        `DNI Responsable` = DNI_str,
        `Responsable Programado` = Trabajador,
        `Equipo` = coalesce(Equipo, "No"),
        `Líder Módulo` = coalesce(Lider_Modulo, "No asignado"),
        `Día Programado` = Dia_Programado,
        `Fecha Programada` = as.character(Fecha_Programada),
        Módulo = Modulo,
        Turno = Turno_num,
        Válvula = Valvula_num,
        Variedad,
        `Labor Programada` = Labor,
        `Muestra Programada` = coalesce(Muestra_Programada, paste0(pts_esp, " pts")),
        `Tipo de Faltante` = Tipo_Faltante,
        `Puntos Ejecutados` = coalesce(as.integer(n_puntos), 0L)
      ) %>%
      arrange(`Día Programado`, Módulo, Turno, Válvula)
  })
  
  # DATASET 3A-BIS: SOBRANTE (EJECUTADO CON MÁS PUNTOS DE LOS PROGRAMADOS)
  datos_sobrante <- reactive({
    cruce <- cruce_cumplimiento_sobrantes()
    
    empty_sobrante <- tibble(
      `DNI Responsable` = character(0),
      `Responsable Programado` = character(0),
      `Equipo` = character(0),
      `Líder Módulo` = character(0),
      `Día Programado` = character(0),
      `Fecha Programada` = character(0),
      Módulo = character(0),
      Turno = numeric(0),
      Válvula = numeric(0),
      Variedad = character(0),
      `Labor Programada` = character(0),
      `Muestra Programada` = character(0),
      `Tipo de Sobrante` = character(0),
      `Puntos Ejecutados` = integer(0),
      `Puntos Registrados` = character(0),
      `Evaluadores Registrados` = character(0)
    )
    
    if (nrow(cruce) == 0) return(empty_sobrante)
    
    sub <- cruce %>% filter(es_sobrante)
    if (nrow(sub) == 0) return(empty_sobrante)
    
    sub %>%
      transmute(
        `DNI Responsable` = DNI_str,
        `Responsable Programado` = Trabajador,
        `Equipo` = coalesce(Equipo, "No"),
        `Líder Módulo` = coalesce(Lider_Modulo, "No asignado"),
        `Día Programado` = Dia_Programado,
        `Fecha Programada` = as.character(Fecha_Programada),
        Módulo = Modulo,
        Turno = Turno_num,
        Válvula = Valvula_num,
        Variedad,
        `Labor Programada` = Labor,
        `Muestra Programada` = coalesce(Muestra_Programada, paste0(pts_esp, " pts")),
        `Tipo de Sobrante` = paste0(
          "Sobrante (", n_registros, " de ", pts_esp,
          ifelse(pts_esp == 1L, " punto programado", " puntos programados"),
          ifelse(n_registros > n_puntos, " · punto repetido)", ")")
        ),
        `Puntos Ejecutados` = as.integer(n_registros),
        `Puntos Registrados` = puntos_todos_str,
        `Evaluadores Registrados` = evaluadores_reg
      ) %>%
      arrange(`Día Programado`, Módulo, Turno, Válvula)
  })

  # ----------------------------------------------------------------------------
  # DATASET 3B: MOTOR UNIFICADO DE VALIDACIÓN FASE 1 (ARCHIVO SUBIDO vs HISTORIAL SEMANA)
  # ----------------------------------------------------------------------------
  fechas_archivo_subido <- reactive({
    if (!is.null(rv$processed_data) && nrow(rv$processed_data) > 0) {
      col_ev <- names(rv$processed_data)[grepl("^fecha.*eval", names(rv$processed_data), ignore.case = TRUE)][1]
      if (!is.na(col_ev)) {
        fs <- sort(unique(na.omit(extraer_solo_fecha(rv$processed_data[[col_ev]]))))
        if (length(fs) > 0) return(fs)
      }
    }
    if (!is.null(rv$fechas_ultimo_archivo) && length(rv$fechas_ultimo_archivo) > 0) {
      fs2 <- sort(unique(na.omit(as.Date(rv$fechas_ultimo_archivo))))
      if (length(fs2) > 0) return(fs2)
    }
    # Si aún no se ha subido archivo, usar la fecha de hoy (Lima) para iniciar con 0 errores si no hay datos de hoy
    as.Date(lubridate::now(tzone = "America/Lima"))
  })
  
  es_alcance_archivo_activo <- reactive({
    identical(rv$validacion_alcance, "archivo") && length(fechas_archivo_subido()) > 0
  })
  
  validacion_activa_res <- reactive({
    req(conteo_consolidado_activo(), rv_prog$data)
    sem_eval <- semana_eval_activa()
    solo_arch <- es_alcance_archivo_activo()
    fechas_f  <- if (solo_arch) fechas_archivo_subido() else NULL
    
    df_target <- if (solo_arch) {
      if (!is.null(rv$processed_data) && nrow(rv$processed_data) > 0) {
        rv$processed_data
      } else {
        df_all <- conteo_consolidado_activo()
        col_ev <- names(df_all)[grepl("^fecha.*eval", names(df_all), ignore.case = TRUE)][1]
        if (!is.na(col_ev) && length(fechas_f) > 0) {
          f_ev <- extraer_solo_fecha(df_all[[col_ev]])
          df_all[!is.na(f_ev) & (f_ev %in% as.Date(fechas_f)), , drop = FALSE]
        } else {
          df_all
        }
      }
    } else {
      conteo_consolidado_activo()
    }
    
    validar_pre_consolidacion_acp(
      df_c               = df_target,
      df_prog_all        = rv_prog$data,
      sem_eval           = sem_eval,
      df_hist_bd         = rv_conteo_hist$data,
      df_mapa_valvulas   = df_valvulas_mapa_conteo,
      fechas_lote_filtro = fechas_f
    )
  })
  
  aplicar_filtros_master_validacion_prog <- function(df) {
    if (is.null(df) || nrow(df) == 0) return(df)
    if (!is.null(input$filtro_master_dia) && nzchar(input$filtro_master_dia) && "Día Programado" %in% names(df)) {
      df <- df %>% filter(`Día Programado` == input$filtro_master_dia)
    }
    if (!is.null(input$filtro_master_modulo) && nzchar(input$filtro_master_modulo) && "Módulo" %in% names(df)) {
      df <- df %>% filter(`Módulo` == input$filtro_master_modulo)
    }
    if (!is.null(input$filtro_master_turno) && nzchar(input$filtro_master_turno) && "Turno" %in% names(df)) {
      df <- df %>% filter(sub("\\.0+$", "", trimws(as.character(Turno))) == input$filtro_master_turno)
    }
    if (!is.null(input$filtro_master_valvula) && nzchar(input$filtro_master_valvula) && "Válvula" %in% names(df)) {
      df <- df %>% filter(sub("\\.0+$", "", trimws(as.character(`Válvula`))) == input$filtro_master_valvula)
    }
    if (!is.null(input$filtro_master_labor) && nzchar(input$filtro_master_labor) && "Labor Programada" %in% names(df)) {
      df <- df %>% filter(`Labor Programada` == input$filtro_master_labor)
    }
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val_t <- input$filtro_master_trabajador
      df <- df %>% filter(
        (if ("Responsable Programado" %in% names(df)) `Responsable Programado` == val_t else FALSE) |
        (if ("DNI Responsable" %in% names(df)) `DNI Responsable` == val_t else FALSE)
      )
    }
    df
  }
  
  datos_val_faltante <- reactive({
    val <- validacion_activa_res()
    df <- if (!is.null(val$df_faltantes) && nrow(val$df_faltantes) > 0) val$df_faltantes else tibble(
      `Día Programado` = character(0), `Fecha Programada` = character(0), `DNI Responsable` = character(0),
      `Responsable Programado` = character(0), `Líder Módulo` = character(0), Módulo = character(0),
      Turno = numeric(0), Válvula = numeric(0), Variedad = character(0), `Labor Programada` = character(0),
      `Muestra Programada` = character(0), `Tipo de Faltante` = character(0), `Puntos Ejecutados` = integer(0)
    )
    aplicar_filtros_master_validacion_prog(df)
  })
  
  datos_val_sobrante <- reactive({
    val <- validacion_activa_res()
    df <- if (!is.null(val$df_sobrantes) && nrow(val$df_sobrantes) > 0) val$df_sobrantes else tibble(
      `Día Programado` = character(0), `Fecha Programada` = character(0), `DNI Responsable` = character(0),
      `Responsable Programado` = character(0), `Líder Módulo` = character(0), Módulo = character(0),
      Turno = numeric(0), Válvula = numeric(0), Variedad = character(0), `Labor Programada` = character(0),
      `Muestra Programada` = character(0), `Tipo de Sobrante` = character(0), `Puntos Ejecutados` = integer(0),
      `Puntos Registrados` = character(0), `Evaluadores Registrados` = character(0)
    )
    aplicar_filtros_master_validacion_prog(df)
  })
  
  datos_no_programados_fase1 <- reactive({
    val <- validacion_activa_res()
    df_fut <- if (!is.null(val$df_futuros) && nrow(val$df_futuros) > 0) {
      val$df_futuros %>% mutate(`Categoría Error` = "Día Posterior a Hoy")
    } else tibble()
    df_nop <- if (!is.null(val$df_no_programados) && nrow(val$df_no_programados) > 0) {
      d_tmp <- val$df_no_programados
      if (!"Día Programado" %in% names(d_tmp)) d_tmp$`Día Programado` <- "Sin programación"
      if (!"Categoría Error" %in% names(d_tmp)) d_tmp$`Categoría Error` <- "Válvula Sin Programación"
      d_tmp
    } else tibble()
    
    res <- bind_rows(df_fut, df_nop)
    if (nrow(res) == 0) {
      return(tibble(
        `Categoría Error`        = character(0),
        `Motivo Error`           = character(0),
        `Fecha Evaluación`       = character(0),
        `Día Programado`         = character(0),
        Módulo                   = character(0),
        Turno                    = numeric(0),
        Válvula                  = numeric(0),
        Variedad                 = character(0),
        Punto                    = integer(0),
        Labor                    = character(0),
        DNI                      = character(0),
        Evaluador                = character(0),
        `DNI Programado`         = character(0),
        `Responsable Programado` = character(0)
      ))
    }
    
    res <- res %>%
      select(any_of(c(
        "Categoría Error", "Motivo Error", "Fecha Evaluación", "Día Programado",
        "Módulo", "Turno", "Válvula", "Variedad", "Punto", "Labor",
        "DNI", "Evaluador", "DNI Programado", "Responsable Programado"
      )))
    
    if (!is.null(input$filtro_master_dia) && nzchar(input$filtro_master_dia)) {
      res <- res %>% filter(`Día Programado` == input$filtro_master_dia)
    }
    if (!is.null(input$filtro_master_modulo) && nzchar(input$filtro_master_modulo)) {
      res <- res %>% filter(Módulo == input$filtro_master_modulo)
    }
    if (!is.null(input$filtro_master_turno) && nzchar(input$filtro_master_turno) && "Turno" %in% names(res)) {
      res <- res %>% filter(sub("\\.0+$", "", trimws(as.character(Turno))) == input$filtro_master_turno)
    }
    if (!is.null(input$filtro_master_valvula) && nzchar(input$filtro_master_valvula) && "Válvula" %in% names(res)) {
      res <- res %>% filter(sub("\\.0+$", "", trimws(as.character(`Válvula`))) == input$filtro_master_valvula)
    }
    if (!is.null(input$filtro_master_labor) && nzchar(input$filtro_master_labor)) {
      res <- res %>% filter(Labor == input$filtro_master_labor)
    }
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val_t <- input$filtro_master_trabajador
      res <- res %>% filter(
        Evaluador == val_t | DNI == val_t |
        (if ("Responsable Programado" %in% names(res)) `Responsable Programado` == val_t else FALSE) |
        (if ("DNI Programado" %in% names(res)) `DNI Programado` == val_t else FALSE)
      )
    }
    res
  })
  
  # Subconjuntos de Validación (Fase 1):
  #   - Eval. No Asignado: NO bloquea; se atribuye al Líder de Módulo por mala programación
  #   - Ubicación / Variedad / Futuro: SÍ bloquea (ubicación/variedad inválida, válvula sin prog., reevaluado o día futuro)
  datos_eval_no_asignado <- reactive({
    val <- validacion_activa_res()
    res <- if (!is.null(val$df_eval_no_asignado) && nrow(val$df_eval_no_asignado) > 0) {
      val$df_eval_no_asignado
    } else {
      tibble(
        `Categoría Error`        = character(0),
        `Líder Módulo`           = character(0),
        `Motivo Error`           = character(0),
        `Fecha Evaluación`       = character(0),
        `Día Programado`         = character(0),
        Módulo                   = character(0),
        Turno                    = numeric(0),
        Válvula                  = numeric(0),
        Variedad                 = character(0),
        Punto                    = integer(0),
        Labor                    = character(0),
        DNI                      = character(0),
        Evaluador                = character(0),
        `DNI Programado`         = character(0),
        `Responsable Programado` = character(0)
      )
    }
    if (nrow(res) == 0) return(res)
    if (!is.null(input$filtro_master_dia) && nzchar(input$filtro_master_dia)) {
      res <- res %>% filter(`Día Programado` == input$filtro_master_dia)
    }
    if (!is.null(input$filtro_master_modulo) && nzchar(input$filtro_master_modulo)) {
      res <- res %>% filter(Módulo == input$filtro_master_modulo)
    }
    if (!is.null(input$filtro_master_turno) && nzchar(input$filtro_master_turno) && "Turno" %in% names(res)) {
      res <- res %>% filter(sub("\\.0+$", "", trimws(as.character(Turno))) == input$filtro_master_turno)
    }
    if (!is.null(input$filtro_master_valvula) && nzchar(input$filtro_master_valvula) && "Válvula" %in% names(res)) {
      res <- res %>% filter(sub("\\.0+$", "", trimws(as.character(`Válvula`))) == input$filtro_master_valvula)
    }
    if (!is.null(input$filtro_master_labor) && nzchar(input$filtro_master_labor)) {
      res <- res %>% filter(Labor == input$filtro_master_labor)
    }
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val_t <- input$filtro_master_trabajador
      res <- res %>% filter(
        Evaluador == val_t | DNI == val_t |
        `Responsable Programado` == val_t | `DNI Programado` == val_t |
        `Líder Módulo` == val_t
      )
    }
    res
  })
  
  datos_valv_sin_prog_futuro <- reactive({
    datos_no_programados_fase1()
  })

  # Registro de Errores Originales filtrado por Semana / Módulo / Labor / Evaluador
  datos_registro_errores_filtrado <- reactive({
    df_reg <- rv_errores_originales()
    if (is.null(df_reg) || nrow(df_reg) == 0) return(crear_registro_errores_vacio())
    
    if (!is.null(input$filtro_master_semana) && nzchar(input$filtro_master_semana) && input$filtro_master_semana != "todas") {
      sem_sel <- suppressWarnings(as.integer(input$filtro_master_semana))
      if (!is.na(sem_sel) && "Semana_Num" %in% names(df_reg)) {
        df_reg <- df_reg %>% filter(Semana_Num == sem_sel)
      }
    }
    if (!is.null(input$filtro_master_modulo) && nzchar(input$filtro_master_modulo)) {
      df_reg <- df_reg %>% filter(as.character(Modulo) == input$filtro_master_modulo)
    }
    if (!is.null(input$filtro_master_labor) && nzchar(input$filtro_master_labor)) {
      df_reg <- df_reg %>% filter(as.character(Labor) == input$filtro_master_labor)
    }
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val_t <- input$filtro_master_trabajador
      df_reg <- df_reg %>% filter(grepl(val_t, Nombres, fixed = TRUE) | grepl(val_t, DNI, fixed = TRUE))
    }
    df_reg
  })

  # ----------------------------------------------------------------------------
  # DATASET 4: RESUMEN DE ERRORES POR EVALUADOR / RESPONSABLE (FASE 1: CUMPLIMIENTO DE PROGRAMACIÓN)
  # ----------------------------------------------------------------------------
  datos_errores_evaluador <- reactive({
    req(conteo_consolidado_activo(), rv_prog$data)
    solo_arch <- isTRUE(es_alcance_archivo_activo())
    fechas_f  <- if (solo_arch) fechas_archivo_subido() else as.Date(character(0))
    
    df_ff     <- datos_fuera_fecha()
    df_falt   <- if (solo_arch) datos_val_faltante() else datos_faltante()
    df_sobr   <- if (solo_arch) datos_val_sobrante() else datos_sobrante()
    df_nop_f1 <- datos_no_programados_fase1()
    df_reg    <- datos_registro_errores_filtrado()
    if (solo_arch && length(fechas_f) > 0 && nrow(df_reg) > 0) {
      col_f_reg <- intersect(c("Fecha", "Fecha_Evaluacion"), names(df_reg))[1]
      if (!is.na(col_f_reg)) {
        f_r <- extraer_solo_fecha(df_reg[[col_f_reg]])
        df_reg <- df_reg[!is.na(f_r) & (f_r %in% as.Date(fechas_f)), , drop = FALSE]
      }
    }
    
    empty_errores <- tibble(
      DNI = character(0),
      `Responsable` = character(0),
      `Equipo` = character(0),
      `Líder Módulo` = character(0),
      `Fuera de Fecha` = integer(0),
      `Faltante No Ejecutado` = integer(0),
      `Faltante Incompleto` = integer(0),
      `Sobrante` = integer(0),
      `Sin Prog. / Día Futuro` = integer(0),
      `Total Errores` = integer(0),
      `Nivel de Incidencia` = character(0)
    )
    
    err_ff <- if (nrow(df_ff) > 0 && "DNI Responsable" %in% names(df_ff)) {
      df_ff %>%
        group_by(DNI = `DNI Responsable`, Responsable = `Responsable (Evaluador)`) %>%
        summarise(
          `Fuera de Fecha` = n(),
          Lider_FF = first(na.omit(`Líder Módulo`)),
          .groups = "drop"
        )
    } else {
      tibble(DNI = character(0), Responsable = character(0), `Fuera de Fecha` = integer(0), Lider_FF = character(0))
    }
    
    err_falt <- if (nrow(df_falt) > 0 && "DNI Responsable" %in% names(df_falt)) {
      df_falt %>%
        group_by(DNI = `DNI Responsable`, Responsable_Prog = `Responsable Programado`) %>%
        summarise(
          `Faltante No Ejecutado` = sum(grepl("No Ejecutado", `Tipo de Faltante`)),
          `Faltante Incompleto`   = sum(grepl("Incompleto|fuera de secuencia", `Tipo de Faltante`, ignore.case = TRUE)),
          Lider_Falt = first(na.omit(`Líder Módulo`)),
          .groups = "drop"
        )
    } else {
      tibble(DNI = character(0), Responsable_Prog = character(0), `Faltante No Ejecutado` = integer(0), `Faltante Incompleto` = integer(0), Lider_Falt = character(0))
    }
    
    err_sobr <- if (nrow(df_sobr) > 0 && "DNI Responsable" %in% names(df_sobr)) {
      df_sobr %>%
        group_by(DNI = `DNI Responsable`, Responsable_Sobr = `Responsable Programado`) %>%
        summarise(
          `Sobrante` = n(),
          Lider_Sobr = first(na.omit(`Líder Módulo`)),
          .groups = "drop"
        )
    } else {
      tibble(DNI = character(0), Responsable_Sobr = character(0), `Sobrante` = integer(0), Lider_Sobr = character(0))
    }
    
    err_nop <- if (nrow(df_nop_f1) > 0 && "DNI" %in% names(df_nop_f1)) {
      df_nop_f1 %>%
        group_by(DNI = as.character(DNI), Responsable_Nop = as.character(Evaluador)) %>%
        summarise(`Sin Prog. / Día Futuro` = n(), .groups = "drop")
    } else {
      tibble(DNI = character(0), Responsable_Nop = character(0), `Sin Prog. / Día Futuro` = integer(0))
    }
    
    # Complementar con registros de Fase 1 ya guardados en el Registro de Errores Originales (Fuera de Fecha / No Programado)
    err_reg <- if (!is.null(df_reg) && nrow(df_reg) > 0) {
      rows_exp <- lapply(seq_len(nrow(df_reg)), function(i) {
        d_parts <- trimws(unlist(strsplit(as.character(df_reg$DNI[i]), "/")))
        n_parts <- trimws(unlist(strsplit(as.character(df_reg$Nombres[i]), "/")))
        d_parts <- as.character(as.integer(suppressWarnings(as.numeric(d_parts))))
        keep <- which(!is.na(d_parts) & nzchar(d_parts))
        if (length(keep) == 0) return(NULL)
        det_i <- if ("Detalle_Error_Original" %in% names(df_reg)) as.character(df_reg$Detalle_Error_Original[i]) else ""
        es_mp_lider <- grepl("evaluador\\s+no\\s+(programado|asignado)|distinto\\s+al\\s+programado|mala\\s+programaci", det_i, ignore.case = TRUE)
        tibble(
          DNI = d_parts[keep],
          Responsable_Reg = if (length(n_parts) >= max(keep)) n_parts[keep] else n_parts[1],
          Cat = as.character(df_reg$Categoria_Error[i]),
          Es_MP_Lider = rep(es_mp_lider, length(keep))
        )
      })
      df_exp <- bind_rows(rows_exp)
      if (nrow(df_exp) > 0) {
        df_exp %>%
          group_by(DNI) %>%
          summarise(
            Responsable_Reg = first(na.omit(Responsable_Reg)),
            FF_Reg = sum(Cat == "Fuera de Fecha"),
            Nop_Reg = sum(Cat == "No Programado / Muestra" & !Es_MP_Lider),
            .groups = "drop"
          )
      } else {
        tibble(DNI = character(0), Responsable_Reg = character(0), FF_Reg = integer(0), Nop_Reg = integer(0))
      }
    } else {
      tibble(DNI = character(0), Responsable_Reg = character(0), FF_Reg = integer(0), Nop_Reg = integer(0))
    }
    
    df_tot <- err_ff %>%
      full_join(err_falt, by = "DNI") %>%
      full_join(err_sobr, by = "DNI") %>%
      full_join(err_nop, by = "DNI") %>%
      full_join(err_reg, by = "DNI")
    
    if (nrow(df_tot) == 0) return(empty_errores)
    
    res <- df_tot %>%
      mutate(
        `Responsable` = coalesce(Responsable, Responsable_Prog, Responsable_Sobr, Responsable_Nop, Responsable_Reg, DNI),
        `Líder Módulo` = coalesce(Lider_FF, Lider_Falt, Lider_Sobr, "No asignado"),
        `Fuera de Fecha` = pmax(coalesce(`Fuera de Fecha`, 0L), coalesce(FF_Reg, 0L)),
        `Faltante No Ejecutado` = coalesce(`Faltante No Ejecutado`, 0L),
        `Faltante Incompleto` = coalesce(`Faltante Incompleto`, 0L),
        `Sobrante` = coalesce(`Sobrante`, 0L),
        `Sin Prog. / Día Futuro` = pmax(coalesce(`Sin Prog. / Día Futuro`, 0L), coalesce(Nop_Reg, 0L)),
        `Total Errores` = `Fuera de Fecha` + `Faltante No Ejecutado` + `Faltante Incompleto` + `Sobrante` + `Sin Prog. / Día Futuro`,
        `Nivel de Incidencia` = case_when(
          `Total Errores` >= 12 ~ "Crítico",
          `Total Errores` >= 6  ~ "Alto",
          `Total Errores` >= 1  ~ "Medio",
          TRUE                  ~ "Sin errores"
        )
      ) %>%
      filter(`Total Errores` > 0)
    
    if (nrow(res) == 0) return(empty_errores)
    
    m_dni <- master_dni_universe()
    if (!is.null(m_dni) && nrow(m_dni) > 0) {
      res <- res %>%
        left_join(m_dni %>% select(DNI, Equipo), by = "DNI") %>%
        mutate(Equipo = coalesce(Equipo, "No"))
    } else {
      res <- res %>% mutate(Equipo = "No")
    }
    
    res <- res %>%
      select(
        DNI,
        `Responsable`,
        `Equipo`,
        `Líder Módulo`,
        `Fuera de Fecha`,
        `Faltante No Ejecutado`,
        `Faltante Incompleto`,
        `Sobrante`,
        `Sin Prog. / Día Futuro`,
        `Total Errores`,
        `Nivel de Incidencia`
      ) %>%
      arrange(desc(`Total Errores`), desc(`Fuera de Fecha`))
    
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val <- input$filtro_master_trabajador
      res <- res %>% filter(Responsable == val | DNI == val)
    }
    
    res
  })
  
  # ----------------------------------------------------------------------------
  # DATASET 5: PROGRAMACIÓN FILTRADA (CONSOLIDADA)
  # ----------------------------------------------------------------------------
  programacion_filtrada <- reactive({
    req(rv_prog$data)
    df <- rv_prog$data
    
    # 1. Filtro Maestro: Semana (Por defecto 47)
    if (!is.null(input$filtro_master_semana) && nzchar(input$filtro_master_semana) && input$filtro_master_semana != "todas") {
      df <- df %>% filter(Semana_Num == as.integer(input$filtro_master_semana))
    }
    
    # 2. Filtro Maestro: Día de Asignación
    if (!is.null(input$filtro_master_dia) && nzchar(input$filtro_master_dia)) {
      df <- df %>% filter(Dia_Programado == input$filtro_master_dia)
    }
    
    # 3. Filtro Maestro: Módulo Disgregado, Turno y Válvula
    if (!is.null(input$filtro_master_modulo) && nzchar(input$filtro_master_modulo)) {
      df <- df %>% filter(Modulo == input$filtro_master_modulo)
    }
    if (!is.null(input$filtro_master_turno) && nzchar(input$filtro_master_turno) && "Turno" %in% names(df)) {
      df <- df %>% filter(sub("\\.0+$", "", trimws(as.character(Turno))) == input$filtro_master_turno)
    }
    if (!is.null(input$filtro_master_valvula) && nzchar(input$filtro_master_valvula) && "Valvula" %in% names(df)) {
      df <- df %>% filter(sub("\\.0+$", "", trimws(as.character(Valvula))) == input$filtro_master_valvula)
    }
    
    # 4. Filtro Maestro: Labor
    if (!is.null(input$filtro_master_labor) && nzchar(input$filtro_master_labor)) {
      df <- df %>% filter(Labor == input$filtro_master_labor)
    }
    
    # 5. Filtro Maestro: Trabajador / DNI
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val <- input$filtro_master_trabajador
      df <- df %>% filter(Trabajador == val | DNI_o_Codigo == val)
    }
    
    df
  })
  
  # ----------------------------------------------------------------------------
  # RESTABLECER FILTROS (VUELVE A SEMANA ACTUAL DE ONEDRIVE Y LIMPIA CRITERIOS)
  # ----------------------------------------------------------------------------
  observeEvent(input$btn_limpiar_todo, {
    sem_act <- semana_actual_onedrive()
    updateSelectInput(session, "filtro_master_semana", selected = as.character(sem_act))
    updateSelectInput(session, "filtro_master_dia", selected = "")
    updateSelectInput(session, "filtro_master_modulo", selected = "")
    updateSelectInput(session, "filtro_master_turno", selected = "")
    updateSelectInput(session, "filtro_master_valvula", selected = "")
    updateSelectInput(session, "filtro_master_labor", selected = "")
    updateSelectizeInput(session, "filtro_master_trabajador", selected = "")
    
    session$sendCustomMessage("showSonnerToast", list(
      type = "info",
      title = "Filtros restablecidos",
      description = sprintf("Mostrando registros completos de Semana Actual (%d)", sem_act)
    ))
  })
  
  # ----------------------------------------------------------------------------
  # MOTOR DE DATOS DEL MAPA DE EVALUACIONES (CRUCE CONTEO + PROGRAMACIÓN + AUDITORÍA)
  # ----------------------------------------------------------------------------
  metricas_mapa_choices <- c(
    "Órganos Totales"      = "Total_Organos",
    "Botones Florales"     = "Botones Florales",
    "Flores"               = "Flores",
    "Total Floral (B+F)"   = "Total_Floral",
    "Bayas Pequeñas"       = "Bayas Pequeñas",
    "Bayas Grandes Verdes" = "Bayas Grandes Verdes",
    "Fase 1"               = "Fase 1",
    "Fase 2"               = "Fase 2",
    "Bayas Cremas"         = "Bayas Cremas",
    "Bayas Maduras"        = "Bayas Maduras",
    "Bayas Cosechables"    = "Bayas Cosechables",
    "Yemas Hinchadas"      = "Yemas Hinchadas",
    "Plantas Evaluadas"    = "Plantas_Eval",
    "N° Puntos Evaluados"  = "N_Puntos"
  )
  
  datos_mapa_evaluaciones <- reactive({
    df_c <- tryCatch(datos_filtrados(), error = function(e) NULL)
    df_p <- tryCatch(programacion_filtrada(), error = function(e) NULL)
    es_modo_aud <- identical(rv_mapa$modo %||% "auditoria", "auditoria")
    df_ff   <- if (es_modo_aud) tryCatch(datos_fuera_fecha(), error = function(e) tibble()) else tibble()
    df_falt <- if (es_modo_aud) tryCatch(datos_faltante(), error = function(e) tibble()) else tibble()
    df_sobr <- if (es_modo_aud) tryCatch(datos_sobrante(), error = function(e) tibble()) else tibble()
    
    # Filtro por labor exclusivo del Mapa de Programación (solo Conteo de Flores y Conteo de Fases)
    lab_sel <- rv_mapa$labor %||% "ambas"
    labores_permitidas <- if (lab_sel %in% c("Conteo de Flores", "Conteo de Fases")) {
      lab_sel
    } else {
      c("Conteo de Flores", "Conteo de Fases")
    }
    
    if (!is.null(df_p) && nrow(df_p) > 0 && "Labor" %in% names(df_p)) {
      df_p <- df_p %>% filter(Labor %in% labores_permitidas)
    }
    if (!is.null(df_c) && nrow(df_c) > 0) {
      col_lab_f <- if ("Evaluación" %in% names(df_c)) "Evaluación" else names(df_c)[grepl("^evalua", names(df_c), ignore.case = TRUE)][1]
      if (!is.na(col_lab_f)) {
        df_c <- df_c %>% filter(.data[[col_lab_f]] %in% labores_permitidas)
      }
    }
    filtrar_inc_lab <- function(df_inc) {
      if (is.null(df_inc) || nrow(df_inc) == 0) return(tibble())
      cl <- intersect(c("Labor", "Labor Programada", "Evaluación"), names(df_inc))[1]
      if (!is.na(cl)) df_inc %>% filter(.data[[cl]] %in% labores_permitidas) else df_inc
    }
    df_ff   <- filtrar_inc_lab(df_ff)
    df_falt <- filtrar_inc_lab(df_falt)
    df_sobr <- filtrar_inc_lab(df_sobr)
    
    empty_kpis <- list(
      evaluadas = 0L, a_tiempo = 0L, fuera_fecha = 0L, faltantes = 0L, incompletas = 0L,
      no_prog = 0L, programadas = 0L, cumplimiento_pct = 0,
      jornales_total = 0L, jornales_flores = 0L, jornales_fases = 0L,
      dias_activos = 0L, jornales_por_dia = 0,
      plantas_total = 0, plantas_por_valvula = 0, plantas_por_jornal = 0,
      frec_acum_max_pct = 0
    )
    
    if ((is.null(df_c) || nrow(df_c) == 0) && (is.null(df_p) || nrow(df_p) == 0)) {
      return(list(valvulas = tibble(), unmapped = tibble(), ids_filtrados = character(0), kpis = empty_kpis, resumen_eval = tibble(), resumen_dia = tibble()))
    }
    
    col_num_segura <- function(df, nm) {
      if (nm %in% names(df)) suppressWarnings(as.numeric(df[[nm]])) else rep(NA_real_, nrow(df))
    }
    
    # 1. Consolidar evaluaciones ejecutadas por válvula mapeada
    eval_mapped <- tibble(
      id                = character(0),
      n_puntos          = integer(0),
      n_puntos_unicos   = integer(0),
      plantas_eval      = numeric(0),
      evaluadores       = character(0),
      labores_eval      = character(0),
      dia_eval          = character(0),
      prom_yema         = numeric(0),
      prom_boton        = numeric(0),
      prom_flor         = numeric(0),
      prom_peq          = numeric(0),
      prom_verde        = numeric(0),
      prom_f1           = numeric(0),
      prom_f2           = numeric(0),
      prom_crema        = numeric(0),
      prom_madura       = numeric(0),
      prom_cosechable   = numeric(0),
      prom_total_floral = numeric(0),
      prom_total_organos = numeric(0)
    )
    unmapped_c  <- tibble()
    df_c_prep   <- tibble()
    if (!is.null(df_c) && nrow(df_c) > 0) {
      col_mod <- if ("Modulo" %in% names(df_c)) "Modulo" else names(df_c)[grepl("^modul", names(df_c), ignore.case = TRUE)][1]
      col_tur <- if ("Turno" %in% names(df_c)) "Turno" else names(df_c)[grepl("^turno", names(df_c), ignore.case = TRUE)][1]
      col_val <- if ("Valvula" %in% names(df_c)) "Valvula" else names(df_c)[grepl("^valv", names(df_c), ignore.case = TRUE)][1]
      col_lab <- if ("Evaluación" %in% names(df_c)) "Evaluación" else names(df_c)[grepl("^evalua", names(df_c), ignore.case = TRUE)][1]
      col_fec <- if ("Fecha de Evaluación" %in% names(df_c)) "Fecha de Evaluación" else names(df_c)[grepl("^fecha.*eval", names(df_c), ignore.case = TRUE)][1]
      col_dni <- if ("DNI" %in% names(df_c)) "DNI" else names(df_c)[grepl("^dni", names(df_c), ignore.case = TRUE)][1]
      col_nom <- if ("Nombres" %in% names(df_c)) "Nombres" else names(df_c)[grepl("^nom", names(df_c), ignore.case = TRUE)][1]
      col_pto <- if ("Punto" %in% names(df_c)) "Punto" else names(df_c)[grepl("^punto", names(df_c), ignore.case = TRUE)][1]
      col_mue <- intersect(c("Muestra", "Muestras"), names(df_c))[1]
      
      dias_nom <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
      f_d <- if (!is.na(col_fec)) extraer_solo_fecha(df_c[[col_fec]]) else as.Date(rep(NA, nrow(df_c)))
      w_d <- suppressWarnings(lubridate::wday(f_d, week_start = 1))
      dia_eval_vec <- ifelse(!is.na(w_d) & w_d >= 1 & w_d <= 7, dias_nom[w_d], NA_character_)
      
      v_mues_raw <- if (!is.na(col_mue)) suppressWarnings(as.numeric(df_c[[col_mue]])) else rep(NA_real_, nrow(df_c))
      v_mues_raw[is.na(v_mues_raw) | v_mues_raw < 0] <- 0
      
      dni_raw_v <- if (!is.na(col_dni)) sub("\\.0+$", "", trimws(as.character(df_c[[col_dni]]))) else rep("", nrow(df_c))
      nom_raw_v <- if (!is.na(col_nom)) trimws(as.character(df_c[[col_nom]])) else rep("", nrow(df_c))
      pers_key  <- ifelse(nzchar(dni_raw_v) & dni_raw_v != "NA", dni_raw_v, nom_raw_v)
      
      df_c_prep <- df_c %>%
        mutate(
          id_mapa      = resolver_id_mapa(.data[[col_mod]], .data[[col_tur]], .data[[col_val]]),
          Mod_Src      = as.character(.data[[col_mod]]),
          Tur_Src      = suppressWarnings(as.integer(as.numeric(.data[[col_tur]]))),
          Val_Src      = suppressWarnings(as.integer(as.numeric(.data[[col_val]]))),
          Valv_Key     = paste0(Mod_Src, "-", Tur_Src, "-", Val_Src),
          Var_Src      = if ("Variedad" %in% names(df_c)) as.character(Variedad) else "",
          Lab_Src      = if (!is.na(col_lab)) as.character(.data[[col_lab]]) else "",
          Eval_Src     = nom_raw_v,
          Pers_Key     = pers_key,
          Fecha_Eval   = f_d,
          Pto_Src      = if (!is.na(col_pto)) as.character(.data[[col_pto]]) else "1",
          Dia_Eval     = dia_eval_vec,
          v_muestra    = v_mues_raw,
          v_yema       = col_num_segura(df_c, "Yemas Hinchadas"),
          v_boton      = col_num_segura(df_c, "Botones Florales"),
          v_flor       = col_num_segura(df_c, "Flores"),
          v_peq        = col_num_segura(df_c, "Bayas Pequeñas"),
          v_verde      = col_num_segura(df_c, "Bayas Grandes Verdes"),
          v_f1         = col_num_segura(df_c, "Fase 1"),
          v_f2         = col_num_segura(df_c, "Fase 2"),
          v_crema      = col_num_segura(df_c, "Bayas Cremas"),
          v_madura     = col_num_segura(df_c, "Bayas Maduras"),
          v_cosech     = col_num_segura(df_c, "Bayas Cosechables")
        )
      
      calc_pl <- function(val_v, mues_v, mask) {
        if (!any(mask)) return(0)
        m_tot <- sum(mues_v[mask], na.rm = TRUE)
        if (is.na(m_tot) || m_tot <= 0) return(0)
        round(sum(val_v[mask], na.rm = TRUE) / m_tot, 2)
      }
      
      unmapped_c <- df_c_prep %>%
        filter(is.na(id_mapa)) %>%
        group_by(Módulo = Mod_Src, Turno = Tur_Src, Válvula = Val_Src, Variedad = Var_Src) %>%
        summarise(
          `Puntos Evaluados` = n(),
          `Plantas` = sum(v_muestra, na.rm = TRUE),
          Labores = paste(sort(unique(na.omit(Lab_Src))), collapse = ", "),
          Evaluadores = paste(sort(unique(na.omit(Eval_Src[nzchar(Eval_Src)]))), collapse = ", "),
          `Botón / pl` = calc_pl(v_boton, v_muestra, grepl("flor", Lab_Src, ignore.case = TRUE)),
          `Flor / pl` = calc_pl(v_flor, v_muestra, grepl("flor", Lab_Src, ignore.case = TRUE)),
          `Madura / pl` = calc_pl(v_madura, v_muestra, grepl("fase", Lab_Src, ignore.case = TRUE)),
          .groups = "drop"
        ) %>%
        mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), 0, .x)))
      
      eval_mapped <- df_c_prep %>%
        filter(!is.na(id_mapa)) %>%
        group_by(id = id_mapa) %>%
        summarise(
          n_puntos        = n(),
          n_puntos_unicos = n_distinct(paste(Lab_Src, Pto_Src)),
          plantas_eval    = sum(v_muestra, na.rm = TRUE),
          evaluadores     = paste(head(sort(unique(na.omit(Eval_Src[nzchar(Eval_Src)]))), 3), collapse = ", "),
          labores_eval    = paste(sort(unique(na.omit(Lab_Src[nzchar(Lab_Src)]))), collapse = " + "),
          dia_eval        = { d_ok <- na.omit(Dia_Eval); if (length(d_ok) > 0) names(sort(table(d_ok), decreasing = TRUE))[1] else NA_character_ },
          prom_yema       = calc_pl(v_yema,   v_muestra, grepl("flor", Lab_Src, ignore.case = TRUE)),
          prom_boton      = calc_pl(v_boton,  v_muestra, grepl("flor", Lab_Src, ignore.case = TRUE)),
          prom_flor       = calc_pl(v_flor,   v_muestra, grepl("flor", Lab_Src, ignore.case = TRUE)),
          prom_peq        = calc_pl(v_peq,    v_muestra, grepl("fase", Lab_Src, ignore.case = TRUE)),
          prom_verde      = calc_pl(v_verde,  v_muestra, grepl("fase", Lab_Src, ignore.case = TRUE)),
          prom_f1         = calc_pl(v_f1,     v_muestra, grepl("fase", Lab_Src, ignore.case = TRUE)),
          prom_f2         = calc_pl(v_f2,     v_muestra, grepl("fase", Lab_Src, ignore.case = TRUE)),
          prom_crema      = calc_pl(v_crema,  v_muestra, grepl("fase", Lab_Src, ignore.case = TRUE)),
          prom_madura     = calc_pl(v_madura, v_muestra, grepl("fase", Lab_Src, ignore.case = TRUE)),
          prom_cosechable = calc_pl(v_cosech, v_muestra, grepl("fase", Lab_Src, ignore.case = TRUE)),
          .groups         = "drop"
        ) %>%
        mutate(
          across(starts_with("prom_"), ~ ifelse(is.nan(.x) | is.na(.x), 0, round(.x, 2))),
          prom_total_floral  = round(prom_boton + prom_flor, 2),
          # Órganos Totales / planta: suma de los 8 estadios (excluye Bayas Cosechables y Yemas Hinchadas)
          prom_total_organos = round(prom_boton + prom_flor + prom_peq + prom_verde + prom_f1 + prom_f2 + prom_crema + prom_madura, 2)
        )
    }
    
    # 2. Consolidar programación filtrada por válvula mapeada
    prog_mapped <- tibble(
      id              = character(0),
      esta_prog       = logical(0),
      dia_prog        = character(0),
      trabajador_prog = character(0),
      labores_prog    = character(0)
    )
    df_p_prep <- tibble()
    if (!is.null(df_p) && nrow(df_p) > 0) {
      df_p_prep <- df_p %>%
        mutate(
          id_mapa  = resolver_id_mapa(Modulo, Turno, Valvula),
          Valv_Key = paste0(
            as.character(Modulo), "-",
            suppressWarnings(as.integer(as.numeric(Turno))), "-",
            suppressWarnings(as.integer(as.numeric(Valvula)))
          )
        )
      prog_mapped <- df_p_prep %>%
        filter(!is.na(id_mapa)) %>%
        group_by(id = id_mapa) %>%
        summarise(
          esta_prog       = TRUE,
          dia_prog        = first(na.omit(as.character(Dia_Programado))),
          trabajador_prog = paste(head(sort(unique(na.omit(as.character(Trabajador)))), 2), collapse = ", "),
          labores_prog    = paste(sort(unique(na.omit(as.character(Labor)))), collapse = " + "),
          .groups         = "drop"
        )
    }
    
    # 3. IDs con incidencia Fuera de Fecha y Faltante
    ids_ff <- if (nrow(df_ff) > 0 && all(c("Módulo", "Turno", "Válvula") %in% names(df_ff))) {
      unique(na.omit(resolver_id_mapa(df_ff$Módulo, df_ff$Turno, df_ff$Válvula)))
    } else character(0)
    
    ids_falt_0 <- if (nrow(df_falt) > 0 && all(c("Módulo", "Turno", "Válvula", "Tipo de Faltante") %in% names(df_falt))) {
      sub0 <- df_falt %>% filter(grepl("No Ejecutado", `Tipo de Faltante`))
      unique(na.omit(resolver_id_mapa(sub0$Módulo, sub0$Turno, sub0$Válvula)))
    } else character(0)
    
    ids_incomp <- unique(c(
      if (nrow(df_falt) > 0 && all(c("Módulo", "Turno", "Válvula", "Tipo de Faltante") %in% names(df_falt))) {
        subi <- df_falt %>% filter(grepl("Incompleto|fuera de secuencia", `Tipo de Faltante`, ignore.case = TRUE))
        unique(na.omit(resolver_id_mapa(subi$Módulo, subi$Turno, subi$Válvula)))
      } else character(0),
      if (nrow(df_sobr) > 0 && all(c("Módulo", "Turno", "Válvula") %in% names(df_sobr))) {
        unique(na.omit(resolver_id_mapa(df_sobr$Módulo, df_sobr$Turno, df_sobr$Válvula)))
      } else character(0)
    ))
    
    # 4. Unir todo contra el universo de válvulas activas
    ids_activos <- unique(c(eval_mapped$id, prog_mapped$id))
    if (length(ids_activos) == 0) {
      return(list(valvulas = tibble(), unmapped = unmapped_c, ids_filtrados = character(0), kpis = empty_kpis, resumen_eval = tibble(), resumen_dia = tibble()))
    }
    
    df_res <- df_valvulas_mapa_conteo %>%
      filter(id %in% ids_activos) %>%
      select(id, codigo, codigo_norm, Sector, Módulo, Módulo_Sub, Turno, Válvula, Variedad, Área) %>%
      left_join(prog_mapped, by = "id") %>%
      left_join(eval_mapped, by = "id") %>%
      mutate(
        esta_prog    = coalesce(esta_prog, FALSE),
        n_puntos     = coalesce(n_puntos, 0L),
        plantas_eval = coalesce(plantas_eval, 0),
        tiene_ff     = id %in% ids_ff,
        es_falt_0    = id %in% ids_falt_0,
        es_incomp    = id %in% ids_incomp,
        estado = case_when(
          es_falt_0 & n_puntos == 0 ~ "faltante",
          es_incomp                 ~ "incompleto",
          tiene_ff                  ~ "fuera_fecha",
          n_puntos > 0 & !esta_prog ~ "no_prog",
          n_puntos > 0 & esta_prog  ~ "ok",
          esta_prog & n_puntos == 0 ~ "faltante",
          TRUE                      ~ "sin_actividad"
        ),
        dia_principal   = coalesce(dia_prog, dia_eval, ""),
        labores         = coalesce(if_else(nzchar(coalesce(labores_eval, "")), labores_eval, NA_character_), labores_prog, ""),
        evaluadores     = coalesce(evaluadores, ""),
        trabajador_prog = coalesce(trabajador_prog, ""),
        across(starts_with("prom_"), ~ coalesce(.x, 0))
      )
    
    # 5. Métricas operativas: Jornales por evaluación, por día, Plantas, Pl/Válvula, Pl/Jornal, Frecuencia acumulada, Cumplimiento
    contar_jornales <- function(df_sub) {
      if (is.null(df_sub) || nrow(df_sub) == 0) return(0L)
      ok <- nzchar(df_sub$Pers_Key) & !is.na(df_sub$Fecha_Eval)
      if (!any(ok)) {
        ok2 <- nzchar(df_sub$Pers_Key) & !is.na(df_sub$Dia_Eval)
        if (!any(ok2)) return(0L)
        return(as.integer(n_distinct(paste(df_sub$Pers_Key[ok2], df_sub$Dia_Eval[ok2]))))
      }
      as.integer(n_distinct(paste(df_sub$Pers_Key[ok], df_sub$Fecha_Eval[ok])))
    }
    
    lab_list <- if (lab_sel %in% c("Conteo de Flores", "Conteo de Fases")) lab_sel else c("Conteo de Flores", "Conteo de Fases")
    resumen_eval_rows <- lapply(lab_list, function(lb) {
      sub_c <- if (nrow(df_c_prep) > 0) df_c_prep %>% filter(Lab_Src == lb) else tibble()
      sub_p <- if (nrow(df_p_prep) > 0) df_p_prep %>% filter(Labor == lb) else tibble()
      vp <- if (nrow(sub_p) > 0) n_distinct(sub_p$Valv_Key) else 0L
      ve <- if (nrow(sub_c) > 0) n_distinct(sub_c$Valv_Key) else 0L
      ve_prog <- if (nrow(sub_c) > 0 && nrow(sub_p) > 0) n_distinct(intersect(sub_c$Valv_Key, sub_p$Valv_Key)) else ve
      cump <- if (vp > 0) round(100 * ve_prog / vp, 1) else if (ve > 0) 100 else 0
      jorn <- contar_jornales(sub_c)
      plan <- if (nrow(sub_c) > 0) sum(sub_c$v_muestra, na.rm = TRUE) else 0
      tibble(
        Evaluacion          = lb,
        valv_prog           = as.integer(vp),
        valv_eval           = as.integer(ve),
        cumplimiento_pct    = cump,
        jornales            = as.integer(jorn),
        plantas             = round(plan, 0),
        plantas_por_valvula = if (ve > 0) round(plan / ve, 1) else 0,
        plantas_por_jornal  = if (jorn > 0) round(plan / jorn, 1) else 0
      )
    })
    resumen_eval <- bind_rows(resumen_eval_rows)
    
    # Fila consolidada Total
    vp_tot <- if (nrow(df_p_prep) > 0) n_distinct(df_p_prep$Valv_Key) else 0L
    ve_tot <- if (nrow(df_c_prep) > 0) n_distinct(df_c_prep$Valv_Key) else 0L
    ve_tot_prog <- if (nrow(df_c_prep) > 0 && nrow(df_p_prep) > 0) n_distinct(intersect(df_c_prep$Valv_Key, df_p_prep$Valv_Key)) else ve_tot
    cump_tot <- if (vp_tot > 0) round(100 * ve_tot_prog / vp_tot, 1) else if (ve_tot > 0) 100 else 0
    jorn_tot <- contar_jornales(df_c_prep)
    plan_tot <- if (nrow(df_c_prep) > 0) sum(df_c_prep$v_muestra, na.rm = TRUE) else 0
    
    if (length(lab_list) > 1L) {
      resumen_eval <- bind_rows(
        resumen_eval,
        tibble(
          Evaluacion          = "Total Consolidado",
          valv_prog           = as.integer(vp_tot),
          valv_eval           = as.integer(ve_tot),
          cumplimiento_pct    = cump_tot,
          jornales            = as.integer(jorn_tot),
          plantas             = round(plan_tot, 0),
          plantas_por_valvula = if (ve_tot > 0) round(plan_tot / ve_tot, 1) else 0,
          plantas_por_jornal  = if (jorn_tot > 0) round(plan_tot / jorn_tot, 1) else 0
        )
      )
    }
    
    # Resumen diario (Lunes a Sábado/Domingo con Jornales/día y Frecuencia Acumulada)
    orden_dias <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
    dias_presentes <- unique(c(
      if (nrow(df_p_prep) > 0) as.character(df_p_prep$Dia_Programado) else character(0),
      if (nrow(df_c_prep) > 0) as.character(df_c_prep$Dia_Eval) else character(0)
    ))
    dias_presentes <- intersect(orden_dias, dias_presentes[!is.na(dias_presentes) & nzchar(dias_presentes)])
    
    resumen_dia <- if (length(dias_presentes) > 0) {
      denom_frec <- if (vp_tot > 0) vp_tot else max(ve_tot, 1L)
      rows_d <- lapply(dias_presentes, function(d_nm) {
        sc <- if (nrow(df_c_prep) > 0) df_c_prep %>% filter(Dia_Eval == d_nm) else tibble()
        sp <- if (nrow(df_p_prep) > 0) df_p_prep %>% filter(Dia_Programado == d_nm) else tibble()
        vp_d <- if (nrow(sp) > 0) n_distinct(sp$Valv_Key) else 0L
        ve_d <- if (nrow(sc) > 0) n_distinct(sc$Valv_Key) else 0L
        ve_d_prog <- if (nrow(sc) > 0 && nrow(sp) > 0) n_distinct(intersect(sc$Valv_Key, sp$Valv_Key)) else ve_d
        cump_d <- if (vp_d > 0) round(100 * ve_d_prog / vp_d, 1) else if (ve_d > 0) 100 else 0
        j_d  <- contar_jornales(sc)
        pl_d <- if (nrow(sc) > 0) sum(sc$v_muestra, na.rm = TRUE) else 0
        tibble(
          Dia                 = d_nm,
          jornales            = as.integer(j_d),
          valv_prog           = as.integer(vp_d),
          valv_eval           = as.integer(ve_d),
          cumplimiento_pct    = cump_d,
          plantas             = round(pl_d, 0),
          plantas_por_valvula = if (ve_d > 0) round(pl_d / ve_d, 1) else 0,
          plantas_por_jornal  = if (j_d > 0) round(pl_d / j_d, 1) else 0
        )
      })
      bind_rows(rows_d) %>%
        mutate(
          frec_acum_valv = cumsum(valv_eval),
          frec_acum_pct  = pmin(100, round(100 * frec_acum_valv / denom_frec, 1))
        )
    } else tibble()
    
    n_dias_act <- if (nrow(resumen_dia) > 0) sum(resumen_dia$jornales > 0, na.rm = TRUE) else 0L
    jorn_flores <- {
      r <- resumen_eval %>% filter(Evaluacion == "Conteo de Flores")
      if (nrow(r) > 0) r$jornales[1] else 0L
    }
    jorn_fases <- {
      r <- resumen_eval %>% filter(Evaluacion == "Conteo de Fases")
      if (nrow(r) > 0) r$jornales[1] else 0L
    }
    
    # Calcular ids_filtrados para auto-zoom cuando el usuario aplica filtros activos
    hay_filtro_focal <- nzchar(coalesce(input$filtro_master_modulo, "")) ||
                        nzchar(coalesce(input$filtro_master_turno, "")) ||
                        nzchar(coalesce(input$filtro_master_valvula, "")) ||
                        nzchar(coalesce(input$filtro_master_dia, "")) ||
                        nzchar(coalesce(input$filtro_master_trabajador, "")) ||
                        nzchar(coalesce(input$filtro_master_labor, ""))
    ids_foc <- if (hay_filtro_focal) {
      if (nzchar(coalesce(input$filtro_master_modulo, "")) &&
          !nzchar(coalesce(input$filtro_master_turno, "")) &&
          !nzchar(coalesce(input$filtro_master_valvula, "")) &&
          !nzchar(coalesce(input$filtro_master_dia, "")) &&
          !nzchar(coalesce(input$filtro_master_trabajador, ""))) {
        df_valvulas_mapa_conteo %>%
          filter(Módulo_Sub == input$filtro_master_modulo | Modulo_Base == input$filtro_master_modulo) %>%
          pull(id)
      } else {
        df_res$id
      }
    } else {
      character(0)
    }
    
    kpis <- list(
      programadas         = sum(df_res$esta_prog, na.rm = TRUE),
      evaluadas           = sum(df_res$n_puntos > 0, na.rm = TRUE),
      a_tiempo            = sum(df_res$estado == "ok", na.rm = TRUE),
      fuera_fecha         = sum(df_res$estado == "fuera_fecha", na.rm = TRUE),
      faltantes           = sum(df_res$estado == "faltante", na.rm = TRUE),
      incompletas         = sum(df_res$estado == "incompleto", na.rm = TRUE),
      no_prog             = sum(df_res$estado == "no_prog", na.rm = TRUE),
      cumplimiento_pct    = cump_tot,
      jornales_total      = as.integer(jorn_tot),
      jornales_flores     = as.integer(jorn_flores),
      jornales_fases      = as.integer(jorn_fases),
      dias_activos        = as.integer(n_dias_act),
      jornales_por_dia    = if (n_dias_act > 0) round(jorn_tot / n_dias_act, 1) else 0,
      plantas_total       = round(plan_tot, 0),
      plantas_por_valvula = if (ve_tot > 0) round(plan_tot / ve_tot, 1) else 0,
      plantas_por_jornal  = if (jorn_tot > 0) round(plan_tot / jorn_tot, 1) else 0,
      frec_acum_max_pct   = if (nrow(resumen_dia) > 0) max(resumen_dia$frec_acum_pct, na.rm = TRUE) else 0
    )
    
    list(
      valvulas      = df_res,
      unmapped      = unmapped_c,
      ids_filtrados = ids_foc,
      kpis          = kpis,
      resumen_eval  = resumen_eval,
      resumen_dia   = resumen_dia
    )
  })
  
  # ----------------------------------------------------------------------------
  # BADGES DE PESTAÑAS (NUMERALES REACTIVOS)
  # ----------------------------------------------------------------------------
  output$ui_tab_datos_badge <- renderUI({
    req(conteo_consolidado_activo())
    tags$span(class = "ek-tab-badge", format(nrow(datos_tabla_datos()), big.mark = ","))
  })
  
  output$ui_tab_mapa_badge <- renderUI({
    res <- datos_mapa_evaluaciones()
    n_ev <- res$kpis$evaluadas
    n_pr <- res$kpis$programadas
    txt <- if (n_pr > 0) paste0(n_ev, "/", n_pr) else paste0(n_ev, " válv.")
    tags$span(class = "ek-tab-badge ek-tab-badge-info", txt)
  })
  
  output$ui_tab_validacion_badge <- renderUI({
    req(conteo_consolidado_activo(), rv_prog$data)
    n_tot <- nrow(datos_val_faltante()) + nrow(datos_val_sobrante()) + nrow(datos_valv_sin_prog_futuro())
    clase <- if (n_tot > 0) "ek-tab-badge ek-tab-badge-danger" else "ek-tab-badge ek-tab-badge-success"
    tags$span(class = clase, format(n_tot, big.mark = ","))
  })
  
  output$ui_tab_prog_badge <- renderUI({
    req(rv_prog$data)
    tags$span(class = "ek-tab-badge", format(nrow(programacion_filtrada()), big.mark = ","))
  })
  
  # ----------------------------------------------------------------------------
  # INFORMACIÓN DERECHA DE TOOLBAR & HEADER
  # ----------------------------------------------------------------------------
  output$ui_toolbar_right_info <- renderUI({
    tab <- rv$active_tab
    sem_ev <- semana_eval_activa()
    texto_corte <- obtener_texto_corte_auditoria(sem_ev)
    sem_label <- if (!is.null(input$filtro_master_semana) && input$filtro_master_semana == "todas") "Consolidado" else paste("Sem.", sem_ev)
    
    if (tab == "mapa") {
      res <- datos_mapa_evaluaciones()
      tags$div(
        class = "ek-toolbar-meta",
        tags$span(class = "ek-tab-pill-info", sem_label),
        tags$span(class = "ek-toolbar-count",
                  sprintf("%d evaluadas · %d faltantes", res$kpis$evaluadas, res$kpis$faltantes + res$kpis$incompletas))
      )
    } else if (tab == "programacion") {
      req(rv_prog$data)
      tags$div(
        class = "ek-toolbar-meta",
        tags$span(class = "ek-tab-pill-info", sem_label),
        tags$span(class = "ek-toolbar-count",
                  paste(format(nrow(programacion_filtrada()), big.mark = ","), "asignaciones"))
      )
    } else if (tab == "fuera_fecha" && !is.null(conteo_consolidado_activo())) {
      n_ff <- nrow(datos_fuera_fecha())
      tags$div(
        class = "ek-toolbar-meta",
        tags$span(class = "ek-tab-pill-info", texto_corte),
        tags$span(class = "ek-toolbar-count is-warn",
                  paste(format(n_ff, big.mark = ","), "fuera de fecha"))
      )
    } else if (tab == "validacion" && !is.null(conteo_consolidado_activo())) {
      tags$div(
        class = "ek-toolbar-meta",
        tags$span(class = "ek-tab-pill-info", sem_label),
        actionButton(
          "btn_exportar_errores_img_f1",
          label = tagList(
            HTML('<svg width="13" height="13" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" style="margin-right:5px;" aria-hidden="true"><rect x="2" y="2.5" width="12" height="11" rx="1.5"/><circle cx="6" cy="6.5" r="1.1"/><path d="M14 11l-3.2-3.2L5 13.5"/></svg>'),
            tags$span("Reporte Errores (PNG)")
          ),
          class = "ek-bar-btn is-ghost",
          style = "height: 28px; padding: 0 10px; font-size: 11.5px; white-space: nowrap;",
          title = "Exportar resumen visual de errores de Fase 1 como imagen PNG"
        )
      )
    } else if (tab == "errores" && !is.null(conteo_consolidado_activo())) {
      n_evals <- nrow(datos_errores_evaluador())
      tags$div(
        class = "ek-toolbar-meta",
        actionButton(
          "btn_exportar_errores_img_f1",
          label = tagList(
            HTML('<svg width="13" height="13" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" style="margin-right:5px;" aria-hidden="true"><rect x="2" y="2.5" width="12" height="11" rx="1.5"/><circle cx="6" cy="6.5" r="1.1"/><path d="M14 11l-3.2-3.2L5 13.5"/></svg>'),
            tags$span("Exportar Errores (PNG)")
          ),
          class = "ek-bar-btn is-primary",
          style = "height: 28px; padding: 0 10px; font-size: 11.5px;",
          title = "Exportar resumen visual de errores de la tabla como imagen PNG"
        ),
        tags$span(class = "ek-tab-pill-info", texto_corte),
        tags$span(class = "ek-toolbar-count",
                  paste(n_evals, "evaluadores"))
      )
    } else if (!is.null(conteo_consolidado_activo())) {
      tags$div(
        class = "ek-toolbar-meta",
        tags$span(class = "ek-tab-pill-info", texto_corte),
        tags$span(class = "ek-toolbar-count",
                  paste(format(nrow(datos_filtrados()), big.mark = ","), "de", format(nrow(conteo_consolidado_activo()), big.mark = ",")))
      )
    }
  })
  
  output$ui_header_status <- renderUI({
    if (isTRUE(rv_prog$is_syncing)) {
      tagList(tags$span(class = "ek-dot ek-dot-loading"), tags$span("Sincronizando..."))
    } else if (isTRUE(rv$is_loading)) {
      tagList(tags$span(class = "ek-dot ek-dot-loading"), tags$span("Procesando..."))
    } else if (!is.null(conteo_consolidado_activo())) {
      tagList(tags$span(class = "ek-dot ek-dot-success"), tags$span(paste0(format(nrow(datos_filtrados()), big.mark = ","), " filas")))
    } else {
      tagList(tags$span(class = "ek-dot ek-dot-success"), tags$span("Listo"))
    }
  })
  
  output$ui_upload_header_sub <- renderUI({
    if (isTRUE(rv$is_loading)) {
      tags$span(class = "upload-header-filename-loading", rv$loading_step)
    } else if (!is.null(rv$filename)) {
      tags$span(class = "upload-header-filename", title = rv$filename, rv$filename)
    } else if (!is.null(rv_conteo_hist$data)) {
      tags$span(class = "upload-header-filename-db", sprintf("Base histórica conectada (%s)", NOMBRE_RDS_ACTIVO))
    } else {
      tags$span(class = "upload-header-filename-empty", "Sin archivo semanal cargado")
    }
  })
  
  output$ui_upload_header_badge <- renderUI({
    if (isTRUE(rv$is_loading)) {
      tags$span(class = "upload-pill-badge is-loading", "Cargando")
    } else if (!is.null(rv$filename)) {
      tags$span(class = "upload-pill-badge is-loaded", "Cargado")
    } else if (!is.null(rv_conteo_hist$data)) {
      tags$span(class = "upload-pill-badge is-db", "Histórico")
    } else {
      tags$span(class = "upload-pill-badge is-pending", "Pendiente")
    }
  })
  
  output$ui_sidebar_sample_link <- renderUI({
    sample_file <- detectar_excel_local()
    if (is.null(sample_file)) return(NULL)
    tags$div(
      style = "margin-top: 8px;",
      actionLink("btn_load_detected_sample", label = paste("Cargar archivo local:", basename(sample_file)), class = "sample-detect-link")
    )
  })
  
  output$ui_file_metadata <- renderUI({
    if (!is.null(rv$filename)) {
      tags$div(
        class = "file-meta-card",
        tags$div(
          class = "file-meta-info",
          tags$span(class = "ek-dot ek-dot-success"),
          tags$div(class = "file-meta-text",
                   tags$span(class = "file-meta-name", title = rv$filename, rv$filename),
                   tags$span(class = "file-meta-size", paste(formatear_tamano_archivo(rv$file_size), "· Reporte semanal cargado")))
        )
      )
    } else if (!is.null(rv_conteo_hist$data)) {
      tags$div(
        class = "file-meta-card",
        tags$div(
          class = "file-meta-info",
          tags$span(class = "ek-dot ek-dot-success"),
          tags$div(class = "file-meta-text",
                   tags$span(class = "file-meta-name", title = sprintf("Espejo RDS (%s) -> Excel destino: %s", ETIQUETA_ENTORNO_CONTEO, NOMBRE_EXCEL_ACTIVO), NOMBRE_RDS_ACTIVO),
                   tags$span(class = "file-meta-size", paste0("Espejo RDS (", ETIQUETA_ENTORNO_CONTEO, ") · ", format(nrow(rv_conteo_hist$data), big.mark = ","), " filas")))
        )
      )
    } else {
      NULL
    }
  })
  
  # ----------------------------------------------------------------------------
  # ACCIÓN PRIMARIA "CONSOLIDAR ->" INTEGRADA EN HEADER (SIN OBSTRUIR TABLAS)
  # ----------------------------------------------------------------------------
  output$ui_floating_consolidar <- renderUI({
    if (identical(rv$vista_activa, "auditoria_detallada")) return(NULL)
    hay_lote_nuevo <- !is.null(rv$bd_lote_activo) && is.data.frame(rv$bd_lote_activo) && nrow(rv$bd_lote_activo) > 0
    hay_rds_base   <- (!is.null(rv_conteo_hist$bd_raw) && nrow(rv_conteo_hist$bd_raw) > 0) ||
                      (!is.null(rv_conteo_hist$data) && nrow(rv_conteo_hist$data) > 0)
    if (!hay_lote_nuevo && !hay_rds_base) return(NULL)
    
    lbl_cta <- if (hay_lote_nuevo) "Consolidar" else "Auditar Fase 2"
    tit_cta <- if (hay_lote_nuevo) {
      sprintf("Consolidar %s filas nuevas en %s (%s) y pasar a Fase 2", format(nrow(rv$bd_lote_activo), big.mark = ","), NOMBRE_RDS_ACTIVO, ETIQUETA_ENTORNO_CONTEO)
    } else {
      sprintf("Ir a Fase 2 (Auditoría Detallada) sobre la base ya consolidada (%s)", NOMBRE_RDS_ACTIVO)
    }
    
    tags$button(
      id = "btn_abrir_modal_consolidar",
      class = "ek-header-btn is-primary-cta action-button",
      type = "button",
      title = tit_cta,
      tags$span(lbl_cta),
      HTML('<svg width="13" height="13" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M3.5 8h9M8.5 3.5L13 8l-4.5 4.5"/></svg>')
    )
  })
  
  # ----------------------------------------------------------------------------
  # EXPORTAR REPORTE VISUAL DE ERRORES COMO IMAGEN PNG (ESTILO EMIL KOWALSKI)
  # Separado en dos bloques independientes:
  #   1) Errores de Evaluadores (Ejecución en Campo / Calidad de Conteo)
  #   2) Mala Programación (Líderes de Módulo)
  # ----------------------------------------------------------------------------
  construir_tabla_ek_reporte <- function(df, cols_num = character(0), col_total = "Total", border_color = "#e4e4e7") {
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(NULL)
    
    cols_nowrap <- c("DNI", "Válvula", "Hora Subida", "Retraso", "Prog.", "%", col_total)
    
    th_cells <- lapply(names(df), function(nm) {
      es_num <- (nm %in% cols_num) || identical(nm, col_total) || identical(nm, "%") || identical(nm, "Retraso")
      tags$th(
        style = sprintf(
          "padding: 7px 8px; text-align: %s; font-size: 10.5px; font-weight: 500; color: #71717a; background: #fafafa; border-bottom: 1px solid #e4e4e7; white-space: nowrap; letter-spacing: 0.01em;",
          if (es_num) "right" else "left"
        ),
        nm
      )
    })
    
    tr_rows <- lapply(seq_len(nrow(df)), function(i) {
      es_tot <- any(vapply(seq_len(ncol(df)), function(j) identical(as.character(df[[j]][i]), "Total"), logical(1)))
      bg_r <- if (es_tot) "#fafafa" else "#ffffff"
      bt_r <- if (es_tot) "border-top: 1px solid #d4d4d8;" else ""
      bb_r <- if (es_tot) "" else "border-bottom: 1px solid #f4f4f5;"
      
      td_cells <- lapply(seq_len(ncol(df)), function(j) {
        nm  <- names(df)[j]
        val <- df[[j]][i]
        es_num <- (nm %in% cols_num) || identical(nm, col_total) || identical(nm, "%")
        es_tot_col <- identical(nm, col_total)
        
        if (es_num && !identical(nm, "%")) {
          v_n <- suppressWarnings(as.numeric(val))
          es_cero <- !is.na(v_n) && v_n == 0
          txt <- if (is.na(v_n)) "—" else if (es_cero && !es_tot) "·" else format(v_n, big.mark = ",")
          clr <- if (es_cero && !es_tot) "#d4d4d8" else if (es_tot_col) "#09090b" else "#18181b"
          fw  <- if (es_tot || es_tot_col) "600" else if (!es_cero) "500" else "400"
          tags$td(
            style = sprintf(
              "padding: 7px 8px; text-align: right; font-size: 11.5px; font-weight: %s; color: %s; font-variant-numeric: tabular-nums; white-space: nowrap; %s %s",
              fw, clr, bt_r, bb_r
            ),
            if (es_tot_col && !es_cero && !es_tot) {
              tags$span(
                style = "display: inline-block; padding: 1px 7px; border-radius: 6px; background: #f4f4f5; color: #09090b; font-weight: 600; font-size: 11px;",
                txt
              )
            } else {
              txt
            }
          )
        } else {
          txt <- if (is.na(val) || !nzchar(trimws(as.character(val)))) "—" else as.character(val)
          es_dni     <- identical(nm, "DNI")
          es_pct     <- identical(nm, "%")
          es_retraso <- identical(nm, "Retraso")
          es_hora    <- identical(nm, "Hora Subida")
          es_sobr_det <- identical(nm, "Detalle")
          ws_css     <- if (nm %in% cols_nowrap) "white-space: nowrap;" else "white-space: normal; word-break: break-word; line-height: 1.3;"
          clr <- if (es_tot) "#09090b" else if (es_retraso && txt != "—") "#b45309" else if (es_sobr_det && txt != "—") "#c2410c" else if (es_dni || es_pct || identical(nm, "Líder Módulo") || identical(nm, "Módulos")) "#52525b" else "#09090b"
          fw  <- if (es_tot || es_retraso || es_sobr_det || identical(nm, "Evaluador") || identical(nm, "Líder de Módulo")) "600" else "400"
          fs  <- if (es_dni || es_hora || es_retraso || es_sobr_det) "11px" else "11.5px"
          tags$td(
            style = sprintf(
              "padding: 7px 8px; text-align: %s; font-size: %s; font-weight: %s; color: %s; font-variant-numeric: tabular-nums; %s %s %s",
              if (es_pct || es_retraso) "right" else "left",
              fs,
              fw, clr, ws_css, bt_r, bb_r
            ),
            txt
          )
        }
      })
      tags$tr(style = paste0("background:", bg_r, ";"), td_cells)
    })
    
    tags$div(
      style = sprintf("border: 1.5px solid %s; border-radius: 10px; overflow: hidden; background: #ffffff;", border_color),
      tags$table(
        style = "width: 100%; border-collapse: collapse;",
        tags$thead(tags$tr(th_cells)),
        tags$tbody(tr_rows)
      )
    )
  }
  
  construir_bloque_ek <- function(num_paso, titulo, subtitulo, dot_color, total_badge, kpis, tabla_ui, empty_msg, border_color = "#e4e4e7", kpi_match_dot = FALSE) {
    tags$div(
      style = sprintf("margin-top: 18px; padding: 16px 18px; border: 1.5px solid %s; border-radius: 12px; background: #ffffff;", border_color),
      # Cabecera del bloque
      tags$div(
        style = "display: flex; align-items: center; justify-content: space-between; margin-bottom: 12px;",
        tags$div(
          style = "display: flex; align-items: center; gap: 9px;",
          tags$span(
            style = sprintf("width: 7px; height: 7px; border-radius: 999px; background: %s; display: inline-block; flex-shrink: 0;", dot_color)
          ),
          tags$div(
            tags$div(
              style = "font-size: 13px; font-weight: 600; color: #09090b; letter-spacing: -0.015em;",
              paste0(num_paso, " · ", titulo)
            ),
            tags$div(
              style = "font-size: 11px; color: #71717a; margin-top: 1px;",
              subtitulo
            )
          )
        ),
        tags$span(
          style = sprintf(
            "font-size: 11.5px; font-weight: 600; font-variant-numeric: tabular-nums; padding: 3px 9px; border-radius: 999px; border: 1px solid %s; background: %s; color: %s;",
            if (total_badge == 0L) "#bbf7d0" else "#e4e4e7",
            if (total_badge == 0L) "#f0fdf4" else "#fafafa",
            if (total_badge == 0L) "#15803d" else "#09090b"
          ),
          if (total_badge == 0L) "Sin incidencias" else sprintf("%s incidencia%s", format(total_badge, big.mark = ","), if (total_badge == 1L) "" else "s")
        )
      ),
      # Micro-KPIs del bloque
      if (length(kpis) > 0) {
        tags$div(
          style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(120px, 1fr)); gap: 8px; margin-bottom: 12px;",
          lapply(kpis, function(k) {
            es_cero <- (k$val == 0L)
            kpi_bd <- if (isTRUE(kpi_match_dot) && !es_cero) k$dot else "#f4f4f5"
            tags$div(
              style = sprintf("padding: 9px 12px; border: 1px solid %s; border-radius: 8px; background: #fafafa;", kpi_bd),
              tags$div(
                style = "display: flex; align-items: center; gap: 6px; font-size: 10.5px; font-weight: 500; color: #71717a;",
                tags$span(style = sprintf("width: 5px; height: 5px; border-radius: 999px; background: %s; display: inline-block;", if (es_cero) "#d4d4d8" else k$dot)),
                tags$span(k$lbl)
              ),
              tags$div(
                style = sprintf("font-size: 18px; font-weight: 600; font-variant-numeric: tabular-nums; letter-spacing: -0.02em; margin-top: 3px; color: %s;", if (es_cero) "#a1a1aa" else "#09090b"),
                format(k$val, big.mark = ",")
              )
            )
          })
        )
      },
      # Tabla o estado vacío limpio
      if (!is.null(tabla_ui)) {
        tabla_ui
      } else {
        tags$div(
          style = "padding: 14px 16px; border: 1px dashed #e4e4e7; border-radius: 8px; background: #fafafa; text-align: center; font-size: 12px; color: #71717a;",
          empty_msg
        )
      }
    )
  }
  
  abrir_modal_exportar_errores_png <- function(fase = "fase1") {
    es_f2 <- identical(fase, "fase2")
    sem_txt <- if (!is.null(input$filtro_master_semana) && nzchar(input$filtro_master_semana)) {
      if (identical(input$filtro_master_semana, "todas")) "Todas las semanas" else paste0("Semana ", input$filtro_master_semana)
    } else paste0("Semana ", obtener_semana_en_curso_lima())
    
    fechas_arch <- isolate(rv$fechas_ultimo_archivo)
    tiene_arch  <- !is.null(fechas_arch) && length(fechas_arch) > 0 && any(!is.na(fechas_arch))
    alcance_activo_arch <- if (!es_f2) isTRUE(isolate(es_alcance_archivo_activo())) else isTRUE(isolate(es_audit_archivo_activo()))
    solo_arch   <- isTRUE(tiene_arch) && isTRUE(alcance_activo_arch)
    fechas_arch <- if (solo_arch) sort(unique(as.Date(fechas_arch[!is.na(fechas_arch)]))) else as.Date(character(0))
    
    filtrar_por_fechas_arch <- function(df) {
      if (!solo_arch || is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(df)
      col_f <- intersect(c("Fecha", "Fecha Programada", "Fecha de Evaluación", "Fecha Evaluación"), names(df))[1]
      if (is.na(col_f)) return(df)
      f_v <- extraer_solo_fecha(df[[col_f]])
      df[!is.na(f_v) & (f_v %in% fechas_arch), , drop = FALSE]
    }
    
    dia_txt <- if (solo_arch) {
      paste0("Archivo subido (", paste(format(fechas_arch, "%d/%m/%Y"), collapse = ", "), ")")
    } else if (!is.null(input$filtro_master_dia) && nzchar(input$filtro_master_dia) && !identical(input$filtro_master_dia, "todos")) {
      input$filtro_master_dia
    } else {
      "Semana completa"
    }
    
    ahora_lima <- format(lubridate::now(tzone = "America/Lima"), "%d/%m/%Y · %H:%M")
    fname_png <- sprintf(
      "resumen_errores_%s_%s_%s.png",
      if (es_f2) "fase2" else "fase1",
      gsub("[^A-Za-z0-9]+", "", sem_txt),
      format(lubridate::now(tzone = "America/Lima"), "%Y%m%d_%H%M")
    )
    
    agregar_fila_total_ek <- function(df, col_etiqueta, cols_num) {
      if (is.null(df) || nrow(df) == 0) return(df)
      tot_r <- df[1, , drop = FALSE]
      for (nm in names(tot_r)) {
        if (nm %in% cols_num) {
          tot_r[[nm]] <- sum(suppressWarnings(as.numeric(df[[nm]])), na.rm = TRUE)
        } else if (identical(nm, col_etiqueta)) {
          tot_r[[nm]] <- "Total"
        } else if (identical(nm, "%")) {
          tot_r[[nm]] <- "100%"
        } else {
          tot_r[[nm]] <- ""
        }
      }
      bind_rows(df, tot_r)
    }
    
    construir_resumen_lideres <- function(df_mp) {
      if (is.null(df_mp) || nrow(df_mp) == 0) return(NULL)
      c_lid      <- intersect(c("Líder Módulo", "Lider_Modulo", "Líder"), names(df_mp))[1]
      c_mod      <- intersect(c("Módulo", "Modulo"), names(df_mp))[1]
      c_tur      <- intersect(c("Turno", "turno"), names(df_mp))[1]
      c_val      <- intersect(c("Válvula", "Valvula", "valvula"), names(df_mp))[1]
      c_prog     <- intersect(c("Responsable Programado", "Programado a", "Trabajador Programado"), names(df_mp))[1]
      c_dni_prog <- intersect(c("DNI Programado", "DNI_o_Codigo"), names(df_mp))[1]
      c_sub      <- intersect(c("Evaluador", "Nombres", "Responsable (Evaluador)"), names(df_mp))[1]
      c_dni_sub  <- intersect(c("DNI", "DNI Evaluador", "DNI Responsable"), names(df_mp))[1]
      c_lab      <- intersect(c("Labor", "Labor Programada", "Tipo de Evaluación", "Evaluación", ".Labor_MP"), names(df_mp))[1]
      
      norm_v_num <- function(x) sub("\\.0+$", "", trimws(as.character(x)))
      norm_dni_k <- function(x) {
        s <- sub("\\.0+$", "", trimws(as.character(x)))
        ifelse(is.na(s) | s %in% c("", "-", "—", "NA", "NaN"), "", s)
      }
      
      # Lookup DNI -> Nombre (Master DNI + histórico de conteo) para completar nombres faltantes
      dni_nom_map <- character(0)
      tryCatch({
        md <- isolate(rv_master_dni())
        if (!is.null(md) && is.data.frame(md) && all(c("DNI", "Nombre_Completo") %in% names(md))) {
          d_k <- norm_dni_k(md$DNI)
          n_v <- trimws(as.character(md$Nombre_Completo))
          ok  <- nzchar(d_k) & !is.na(n_v) & nzchar(n_v) & (n_v != d_k)
          if (any(ok)) dni_nom_map[d_k[ok]] <- n_v[ok]
        }
        hc <- isolate(rv_conteo_hist$data)
        if (!is.null(hc) && is.data.frame(hc) && nrow(hc) > 0) {
          hc_d <- intersect(c("DNI", "dni"), names(hc))[1]
          hc_n <- intersect(c("Nombres", "Evaluador", "Nombre"), names(hc))[1]
          if (!is.na(hc_d) && !is.na(hc_n)) {
            d_k <- norm_dni_k(hc[[hc_d]])
            n_v <- trimws(as.character(hc[[hc_n]]))
            ok  <- nzchar(d_k) & !is.na(n_v) & nzchar(n_v) & (n_v != d_k) & !(d_k %in% names(dni_nom_map))
            if (any(ok)) {
              idx_u <- !duplicated(d_k[ok])
              dni_nom_map[d_k[ok][idx_u]] <- n_v[ok][idx_u]
            }
          }
        }
      }, error = function(e) NULL)
      
      acortar_nombre_corto <- function(nom_vec) {
        conectores <- c("DE", "DEL", "LA", "LAS", "LOS", "SAN", "SANTA", "Y", "VDA")
        vapply(nom_vec, function(s) {
          s <- trimws(gsub("\\s+", " ", as.character(s)))
          if (is.na(s) || !nzchar(s)) return("")
          # Si viene con varios responsables separados por "/", acortar cada uno
          if (grepl("/", s, fixed = TRUE)) {
            partes <- trimws(strsplit(s, "/", fixed = TRUE)[[1]])
            return(paste(vapply(partes, function(p) acortar_nombre_corto(p), character(1)), collapse = " / "))
          }
          toks <- strsplit(s, " ", fixed = TRUE)[[1]]
          toks_clean <- toks[!(toupper(toks) %in% conectores)]
          if (length(toks_clean) == 0L) toks_clean <- toks
          n <- length(toks_clean)
          if (n <= 2L) return(paste(toks_clean, collapse = " "))
          if (n == 3L) return(paste(toks_clean[1], toks_clean[2]))
          paste(toks_clean[1], toks_clean[n - 1L])
        }, character(1), USE.NAMES = FALSE)
      }
      
      fmt_dni_nombre <- function(dni_vec, nom_vec) {
        d_clean <- norm_dni_k(dni_vec)
        n_clean <- trimws(as.character(nom_vec))
        n_clean[is.na(n_clean) | n_clean %in% c("", "-", "—", "NA", "NaN")] <- ""
        # Si el nombre viene vacío o igual al DNI, intentar resolverlo desde el catálogo
        faltan <- nzchar(d_clean) & (!nzchar(n_clean) | n_clean == d_clean)
        if (any(faltan) && length(dni_nom_map) > 0) {
          res_n <- unname(dni_nom_map[d_clean[faltan]])
          ok_r  <- !is.na(res_n) & nzchar(res_n)
          n_clean[faltan][ok_r] <- res_n[ok_r]
        }
        n_corto <- acortar_nombre_corto(n_clean)
        ifelse(
          nzchar(d_clean) & nzchar(n_corto) & (n_corto != d_clean),
          paste0(d_clean, " - ", n_corto),
          ifelse(
            nzchar(d_clean),
            paste0(d_clean, " - No registrado"),
            ifelse(nzchar(n_corto), n_corto, "—")
          )
        )
      }
      
      n_rows <- nrow(df_mp)
      prog_dni_v <- if (!is.na(c_dni_prog)) df_mp[[c_dni_prog]] else rep("", n_rows)
      prog_nom_v <- if (!is.na(c_prog))     df_mp[[c_prog]]     else rep("", n_rows)
      sub_dni_v  <- if (!is.na(c_dni_sub))  df_mp[[c_dni_sub]]  else rep("", n_rows)
      sub_nom_v  <- if (!is.na(c_sub))      df_mp[[c_sub]]      else rep("", n_rows)
      
      tmp <- tibble(
        Lider = if (!is.na(c_lid)) trimws(as.character(df_mp[[c_lid]])) else "Sin asignar",
        Mod   = if (!is.na(c_mod)) trimws(as.character(df_mp[[c_mod]])) else "-",
        Tur   = if (!is.na(c_tur)) norm_v_num(df_mp[[c_tur]])           else "-",
        Val   = if (!is.na(c_val)) norm_v_num(df_mp[[c_val]])           else "-",
        Prog  = fmt_dni_nombre(prog_dni_v, prog_nom_v),
        Subio = fmt_dni_nombre(sub_dni_v, sub_nom_v),
        Lab   = if (!is.na(c_lab)) trimws(as.character(df_mp[[c_lab]])) else ""
      ) %>%
        mutate(
          Lider = ifelse(is.na(Lider) | !nzchar(Lider), "Sin asignar", Lider),
          Valv_Key = paste0("M", Mod, "-T", Tur, "-V", Val),
          es_flor  = grepl("flor", Lab, ignore.case = TRUE),
          es_fase  = grepl("fase", Lab, ignore.case = TRUE)
        )
      
      res_l <- tmp %>%
        group_by(
          `Líder de Módulo` = Lider,
          `Válvula`         = Valv_Key,
          `Programado`      = Prog,
          `Quien Subió`     = Subio
        ) %>%
        summarise(
          `Pts Conteo` = sum(es_flor, na.rm = TRUE),
          `Pts Fases`  = sum(es_fase, na.rm = TRUE),
          `Total`      = n(),
          .groups = "drop"
        ) %>%
        arrange(`Líder de Módulo`, desc(Total), `Válvula`)
      
      agregar_fila_total_ek(res_l, "Líder de Módulo", c("Pts Conteo", "Pts Fases", "Total"))
    }
    
    if (!es_f2) {
      # ── FASE 1 ──────────────────────────────────────────────────────────────
      df_falt    <- tryCatch(datos_val_faltante(), error = function(e) tibble())
      df_sobr    <- tryCatch(datos_val_sobrante(), error = function(e) tibble())
      df_ff      <- filtrar_por_fechas_arch(tryCatch(datos_fuera_fecha(), error = function(e) tibble()))
      df_ubic    <- filtrar_por_fechas_arch(tryCatch(datos_valv_sin_prog_futuro(), error = function(e) tibble()))
      df_no_asig <- filtrar_por_fechas_arch(tryCatch(datos_eval_no_asignado(), error = function(e) tibble()))
      
      n_falt <- nrow(df_falt); n_sobr <- nrow(df_sobr); n_ff <- nrow(df_ff); n_ubic <- nrow(df_ubic)
      n_eval_tot  <- n_falt + n_sobr + n_ff + n_ubic
      n_lider_tot <- nrow(df_no_asig)
      
      extraer_ev_f1 <- function(df, tipo_lbl, col_resp_cands) {
        if (is.null(df) || nrow(df) == 0) return(tibble(DNI = character(0), Evaluador = character(0), Lider = character(0), Tipo = character(0)))
        cr <- intersect(col_resp_cands, names(df))[1]
        cd <- intersect(c("DNI Responsable", "DNI", "DNI Evaluador"), names(df))[1]
        cl <- intersect(c("Líder Módulo", "Lider_Modulo", "Líder"), names(df))[1]
        tibble(
          DNI       = if (!is.na(cd)) trimws(as.character(df[[cd]])) else "",
          Evaluador = if (!is.na(cr)) trimws(as.character(df[[cr]])) else "Sin especificar",
          Lider     = if (!is.na(cl)) trimws(as.character(df[[cl]])) else "",
          Tipo      = rep(tipo_lbl, nrow(df))
        )
      }
      
      all_ev_f1 <- bind_rows(
        extraer_ev_f1(df_falt, "Faltantes",      c("Responsable Programado", "Trabajador Programado", "Evaluador")),
        extraer_ev_f1(df_sobr, "Sobrantes",      c("Responsable Programado", "Evaluadores Registrados", "Evaluador", "Nombres")),
        extraer_ev_f1(df_ff,   "Fuera de Fecha", c("Responsable (Evaluador)", "Evaluador", "Nombres")),
        extraer_ev_f1(df_ubic, "Ubicación",      c("Evaluador", "Nombres", "Responsable Programado"))
      )
      
      df_res_eval <- if (nrow(all_ev_f1) > 0) {
        r_e <- all_ev_f1 %>%
          mutate(
            Evaluador = ifelse(is.na(Evaluador) | !nzchar(Evaluador), "Sin especificar", Evaluador),
            Lider     = ifelse(is.na(Lider) | !nzchar(Lider), "—", Lider)
          ) %>%
          group_by(DNI, Evaluador) %>%
          summarise(
            `Líder Módulo`   = { l_ok <- unique(Lider[Lider != "—"]); if (length(l_ok) > 0) paste(head(l_ok, 2), collapse = " / ") else "—" },
            `Faltantes`      = sum(Tipo == "Faltantes"),
            `Sobrantes`      = sum(Tipo == "Sobrantes"),
            `Fuera de Fecha` = sum(Tipo == "Fuera de Fecha"),
            `Ubic. / Futuro` = sum(Tipo == "Ubicación"),
            `Total`          = n(),
            .groups = "drop"
          ) %>%
          arrange(desc(Total), Evaluador)
        agregar_fila_total_ek(r_e, "Evaluador", c("Faltantes", "Sobrantes", "Fuera de Fecha", "Ubic. / Futuro", "Total"))
      } else NULL
      
      df_res_lider <- construir_resumen_lideres(df_no_asig)
      
      df_sobr_det_valv <- if (nrow(df_sobr) > 0) {
        norm_v_sobr <- function(x) sub("\\.0+$", "", trimws(as.character(x)))
        c_ev_s   <- intersect(c("Responsable Programado", "Evaluadores Registrados", "Evaluador", "Nombres"), names(df_sobr))[1]
        c_lid_s  <- intersect(c("Líder Módulo", "Lider_Modulo", "Líder"), names(df_sobr))[1]
        c_mod_s  <- intersect(c("Módulo", "Modulo"), names(df_sobr))[1]
        c_tur_s  <- intersect(c("Turno", "turno"), names(df_sobr))[1]
        c_val_s  <- intersect(c("Válvula", "Valvula"), names(df_sobr))[1]
        c_var_s  <- intersect(c("Variedad", "variedad"), names(df_sobr))[1]
        c_lab_s  <- intersect(c("Labor Programada", "Labor"), names(df_sobr))[1]
        c_mues_s <- intersect(c("Muestra Programada"), names(df_sobr))[1]
        c_ejec_s <- intersect(c("Puntos Ejecutados"), names(df_sobr))[1]
        c_preg_s <- intersect(c("Puntos Registrados"), names(df_sobr))[1]
        c_tipo_s <- intersect(c("Tipo de Sobrante"), names(df_sobr))[1]
        
        limpiar_tipo_sobr <- function(x) {
          s <- trimws(as.character(x))
          s <- sub("^Sobrante\\s*\\((.*)\\)$", "\\1", s, ignore.case = TRUE)
          s <- gsub("\\bpuntos programados\\b", "pts", s, ignore.case = TRUE)
          s <- gsub("\\bpunto programado\\b", "pt", s, ignore.case = TRUE)
          ifelse(is.na(s) | !nzchar(s), "—", s)
        }
        
        tibble(
          Evaluador       = if (!is.na(c_ev_s))   trimws(as.character(df_sobr[[c_ev_s]]))   else "—",
          `Líder Módulo`  = if (!is.na(c_lid_s))  trimws(as.character(df_sobr[[c_lid_s]]))  else "—",
          `Válvula`       = paste0(
            "M", if (!is.na(c_mod_s)) trimws(as.character(df_sobr[[c_mod_s]])) else "-",
            "-T", if (!is.na(c_tur_s)) norm_v_sobr(df_sobr[[c_tur_s]]) else "-",
            "-V", if (!is.na(c_val_s)) norm_v_sobr(df_sobr[[c_val_s]]) else "-"
          ),
          Variedad        = if (!is.na(c_var_s))  trimws(as.character(df_sobr[[c_var_s]]))  else "—",
          Labor           = if (!is.na(c_lab_s))  trimws(as.character(df_sobr[[c_lab_s]]))  else "—",
          `Prog.`         = if (!is.na(c_mues_s)) trimws(as.character(df_sobr[[c_mues_s]])) else "—",
          `Ejec.`         = if (!is.na(c_ejec_s)) suppressWarnings(as.integer(df_sobr[[c_ejec_s]])) else NA_integer_,
          `Puntos Reg.`   = if (!is.na(c_preg_s)) trimws(as.character(df_sobr[[c_preg_s]])) else "—",
          Detalle         = if (!is.na(c_tipo_s)) limpiar_tipo_sobr(df_sobr[[c_tipo_s]]) else "—"
        ) %>%
          mutate(
            Evaluador      = ifelse(is.na(Evaluador) | !nzchar(Evaluador), "Sin especificar", Evaluador),
            `Líder Módulo` = ifelse(is.na(`Líder Módulo`) | !nzchar(`Líder Módulo`), "—", `Líder Módulo`)
          ) %>%
          arrange(Evaluador, `Válvula`, Labor)
      } else NULL
      
      df_ff_det_valv <- if (nrow(df_ff) > 0) {
        norm_v_ff <- function(x) sub("\\.0+$", "", trimws(as.character(x)))
        c_ev_ff  <- intersect(c("Responsable (Evaluador)", "Evaluador", "Nombres"), names(df_ff))[1]
        c_lid_ff <- intersect(c("Líder Módulo", "Lider_Modulo", "Líder"), names(df_ff))[1]
        c_mod_ff <- intersect(c("Módulo", "Modulo"), names(df_ff))[1]
        c_tur_ff <- intersect(c("Turno", "turno"), names(df_ff))[1]
        c_val_ff <- intersect(c("Válvula", "Valvula"), names(df_ff))[1]
        c_lab_ff <- intersect(c("Labor", "Labor Programada"), names(df_ff))[1]
        c_sub_ff <- intersect(c("Fecha y Hora Subida", "Fecha Subida"), names(df_ff))[1]
        c_ret_ff <- intersect(c("Retraso", "Motivo Fuera de Fecha"), names(df_ff))[1]
        
        tibble(
          Evaluador = if (!is.na(c_ev_ff))  trimws(as.character(df_ff[[c_ev_ff]]))  else "—",
          Lider     = if (!is.na(c_lid_ff)) trimws(as.character(df_ff[[c_lid_ff]])) else "—",
          Valvula   = paste0(
            "M", if (!is.na(c_mod_ff)) trimws(as.character(df_ff[[c_mod_ff]])) else "-",
            "-T", if (!is.na(c_tur_ff)) norm_v_ff(df_ff[[c_tur_ff]]) else "-",
            "-V", if (!is.na(c_val_ff)) norm_v_ff(df_ff[[c_val_ff]]) else "-"
          ),
          Lab       = if (!is.na(c_lab_ff)) trimws(as.character(df_ff[[c_lab_ff]])) else "",
          Subida    = if (!is.na(c_sub_ff)) trimws(as.character(df_ff[[c_sub_ff]])) else "—",
          Retraso   = if (!is.na(c_ret_ff)) trimws(as.character(df_ff[[c_ret_ff]])) else "—"
        ) %>%
          mutate(
            es_flor = grepl("flor", Lab, ignore.case = TRUE),
            es_fase = grepl("fase", Lab, ignore.case = TRUE)
          ) %>%
          group_by(Evaluador, `Líder Módulo` = Lider, `Válvula` = Valvula) %>%
          summarise(
            `Pts Conteo`  = sum(es_flor, na.rm = TRUE),
            `Pts Fases`   = sum(es_fase, na.rm = TRUE),
            `Hora Subida` = { s_ok <- unique(Subida[nzchar(Subida) & Subida != "—"]); if (length(s_ok) > 0) tail(sort(s_ok), 1) else "—" },
            `Retraso`     = { r_ok <- unique(Retraso[nzchar(Retraso) & Retraso != "—"]); if (length(r_ok) > 0) r_ok[1] else "—" },
            .groups = "drop"
          ) %>%
          arrange(Evaluador, `Válvula`)
      } else NULL
      
      tabla_eval_ui <- if (!is.null(df_res_eval) || !is.null(df_sobr_det_valv) || !is.null(df_ff_det_valv)) {
        tagList(
          construir_tabla_ek_reporte(df_res_eval, c("Faltantes", "Sobrantes", "Fuera de Fecha", "Ubic. / Futuro")),
          if (!is.null(df_sobr_det_valv) && nrow(df_sobr_det_valv) > 0) {
            tags$div(
              style = "margin-top: 12px;",
              tags$div(
                style = "display: flex; align-items: center; gap: 6px; margin-bottom: 6px; font-size: 11px; font-weight: 600; color: #52525b;",
                tags$span(style = "width: 5px; height: 5px; border-radius: 999px; background: #f97316; display: inline-block;"),
                tags$span("Detalle de Sobrantes por Válvula (puntos programados vs. registrados)")
              ),
              construir_tabla_ek_reporte(df_sobr_det_valv, c("Ejec."), col_total = "", border_color = "#f97316")
            )
          },
          if (!is.null(df_ff_det_valv) && nrow(df_ff_det_valv) > 0) {
            tags$div(
              style = "margin-top: 12px;",
              tags$div(
                style = "display: flex; align-items: center; gap: 6px; margin-bottom: 6px; font-size: 11px; font-weight: 600; color: #52525b;",
                tags$span(style = "width: 5px; height: 5px; border-radius: 999px; background: #f59e0b; display: inline-block;"),
                tags$span("Detalle Fuera de Fecha por Válvula (hora subida y tiempo de retraso)")
              ),
              construir_tabla_ek_reporte(df_ff_det_valv, c("Pts Conteo", "Pts Fases"), col_total = "", border_color = "#f59e0b")
            )
          }
        )
      } else NULL
      
      dot_b1 <- if (n_eval_tot > 0L) "#ef4444" else "#10b981"
      dot_b2 <- if (n_lider_tot > 0L) "#8b5cf6" else "#10b981"
      
      bloque_1 <- construir_bloque_ek(
        num_paso      = "01",
        titulo        = "Errores de Evaluadores (Ejecución en Campo)",
        subtitulo     = "Faltantes, sobrantes, cierres fuera de hora y errores de ubicación/variedad",
        dot_color     = dot_b1,
        border_color  = dot_b1,
        kpi_match_dot = TRUE,
        total_badge   = n_eval_tot,
        kpis          = list(
          list(lbl = "Faltantes",      val = n_falt, dot = "#ef4444"),
          list(lbl = "Sobrantes",      val = n_sobr, dot = "#f97316"),
          list(lbl = "Fuera de Fecha", val = n_ff,   dot = "#f59e0b"),
          list(lbl = "Ubic. / Futuro", val = n_ubic, dot = "#dc2626")
        ),
        tabla_ui  = tabla_eval_ui,
        empty_msg = "Sin errores de ejecución por evaluadores en este corte."
      )
      
      bloque_2 <- construir_bloque_ek(
        num_paso      = "02",
        titulo        = "Mala Programación (Líderes de Módulo)",
        subtitulo     = "Válvulas evaluadas por personal distinto al asignado en la programación (responsabilidad del Líder)",
        dot_color     = dot_b2,
        border_color  = dot_b2,
        kpi_match_dot = TRUE,
        total_badge   = n_lider_tot,
        kpis          = list(
          list(lbl = "Pts Mal Prog.",        val = n_lider_tot, dot = "#8b5cf6"),
          list(lbl = "Válvulas Afectadas",   val = if (!is.null(df_res_lider)) max(0L, nrow(df_res_lider) - 1L) else 0L, dot = "#6366f1"),
          list(lbl = "Líderes Involucrados", val = if (!is.null(df_res_lider)) length(unique(df_res_lider$`Líder de Módulo`[df_res_lider$`Líder de Módulo` != "Total"])) else 0L, dot = "#a855f7")
        ),
        tabla_ui  = construir_tabla_ek_reporte(df_res_lider, c("Pts Conteo", "Pts Fases")),
        empty_msg = "Sin incidencias de mala programación por líderes de módulo."
      )
      
      titulo_rep <- "Resumen de Errores · Fase 1"
      resumen_header_txt <- sprintf("%s ejecución · %s mala prog.", format(n_eval_tot, big.mark = ","), format(n_lider_tot, big.mark = ","))
    } else {
      # ── FASE 2 · Resumen en lenguaje simple para operarios (Conteo + Fases) ──────────
      df_all <- tryCatch(datos_resumen_errores_f2_all_disp(), error = function(e) tibble())
      if (is.null(df_all) || !is.data.frame(df_all)) df_all <- tibble()
      n_tot_v <- nrow(df_all)
      
      v_cat <- function(pat) if (n_tot_v > 0) grepl(pat, as.character(df_all$`Categoría`), ignore.case = TRUE) else logical(0)
      v_lab <- function(pat) if (n_tot_v > 0) grepl(pat, as.character(df_all$Labores), ignore.case = TRUE) else logical(0)
      m_dig <- v_cat("digitaci|dispersi|at[ií]pic|vac[ií]o")
      m_mal <- v_cat("mala evaluaci")
      m_dup <- v_cat("duplic")
      m_fl  <- v_lab("flores")
      m_fa  <- v_lab("fases")
      m_cor <- if (n_tot_v > 0) df_all$Estado %in% c("Corregido", "Eliminado") else logical(0)
      
      n_cor <- sum(m_cor); n_pen <- n_tot_v - n_cor
      n_eval_tot  <- n_tot_v
      n_lider_tot <- 0L
      
      norm_dni_f2 <- function(x) sub("^0+", "", sub("\\.0+$", "", trimws(as.character(x))))
      acortar_ev_f2 <- function(nom_vec) {
        conectores <- c("DE", "DEL", "LA", "LAS", "LOS", "SAN", "SANTA", "Y", "VDA")
        vapply(nom_vec, function(s) {
          s <- trimws(gsub("\\s+", " ", as.character(s)))
          if (is.na(s) || !nzchar(s)) return("Sin especificar")
          toks <- strsplit(s, " ", fixed = TRUE)[[1]]
          tk <- toks[!(toupper(toks) %in% conectores)]
          if (length(tk) == 0L) tk <- toks
          n <- length(tk)
          out <- if (n <= 2L) paste(tk, collapse = " ") else if (n == 3L) paste(tk[1], tk[2]) else paste(tk[1], tk[n - 1L])
          tools::toTitleCase(tolower(out))
        }, character(1), USE.NAMES = FALSE)
      }
      
      # Explicación en palabras simples de qué pasó y qué debe revisar el operario
      vars_conocidas <- c("Botones Florales", "Flores", "Yemas Hinchadas", "Bayas Pequeñas", "Bayas Grandes Verdes",
                          "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras", "Plantas")
      explicar_error_simple <- function(categoria, detalle) {
        cat_t <- tolower(as.character(categoria)); det <- as.character(detalle)
        if (is.na(det)) det <- ""
        if (grepl("mala evaluaci", cat_t)) {
          return("El conteo salió muy distinto al de la semana anterior. Volver a contar o confirmar que el dato es correcto.")
        }
        if (grepl("duplic", cat_t)) {
          return("Esta válvula/punto se registró más de una vez el mismo día. Revisar cuál es el registro correcto.")
        }
        encontradas <- vars_conocidas[vapply(vars_conocidas, function(v) grepl(v, det, ignore.case = TRUE), logical(1))]
        revisar <- if (length(encontradas) > 0) paste0(" Revisar: ", paste(encontradas, collapse = ", "), ".") else ""
        if (grepl("plantas.{0,40}\\b0\\b|\\b0\\b.{0,20}plantas", det, ignore.case = TRUE)) {
          return("Se anotó 0 plantas. Revisar el dato de plantas.")
        }
        if (grepl("vac[ií]o|falt", det, ignore.case = TRUE)) {
          return(paste0("Hay un dato vacío en el registro.", revisar))
        }
        if (grepl("at[ií]pic|extremo", det, ignore.case = TRUE)) {
          return(paste0("Un número está muy fuera de lo normal; posible error al anotarlo.", revisar))
        }
        paste0("Los puntos de esta válvula tienen conteos muy diferentes entre sí; posible error al anotar.", revisar)
      }
      
      # Líder de Módulo por DNI (y módulo cuando existe) desde la programación activa
      dp_f2 <- tryCatch(isolate(rv_prog$data), error = function(e) NULL)
      map_lid <- if (!is.null(dp_f2) && is.data.frame(dp_f2) && nrow(dp_f2) > 0 && all(c("DNI_o_Codigo", "Lider_Modulo") %in% names(dp_f2))) {
        mod_col <- intersect(c("Modulo", "Módulo"), names(dp_f2))[1]
        tibble(
          DNI_k = norm_dni_f2(dp_f2$DNI_o_Codigo),
          Mod_k = if (!is.na(mod_col)) sub("\\.0+$", "", trimws(as.character(dp_f2[[mod_col]]))) else "",
          Lid   = trimws(as.character(dp_f2$Lider_Modulo))
        ) %>% filter(nzchar(DNI_k), !is.na(Lid), nzchar(Lid))
      } else tibble(DNI_k = character(0), Mod_k = character(0), Lid = character(0))
      lid_por_dni_mod <- map_lid %>% distinct(DNI_k, Mod_k, .keep_all = TRUE)
      lid_por_dni     <- map_lid %>% group_by(DNI_k) %>% summarise(Lid = names(sort(table(Lid), decreasing = TRUE))[1], .groups = "drop")
      
      df_f2_ev <- if (n_tot_v > 0) {
        tmp_e <- df_all %>%
          mutate(
            .cor = m_cor, .fl = m_fl, .fa = m_fa,
            .msg = mapply(explicar_error_simple, `Categoría`, `Error Detectado`, USE.NAMES = FALSE),
            DNI_k = norm_dni_f2(DNI),
            Mod_k = sub("\\.0+$", "", sub("^M([^-]+)-.*$", "\\1", as.character(`Ubicación`)))
          )
        k_full <- paste(lid_por_dni_mod$DNI_k, lid_por_dni_mod$Mod_k)
        l1 <- lid_por_dni_mod$Lid[match(paste(tmp_e$DNI_k, tmp_e$Mod_k), k_full)]
        l2 <- lid_por_dni$Lid[match(tmp_e$DNI_k, lid_por_dni$DNI_k)]
        tmp_e$Lider_Ref <- dplyr::coalesce(l1, l2)
        tmp_e
      } else tibble()
      
      chip_ek <- function(txt, bg, fg, bd) {
        tags$span(
          style = sprintf("display: inline-block; padding: 2px 9px; border-radius: 999px; font-size: 11px; font-weight: 600; white-space: nowrap; background: %s; color: %s; border: 1px solid %s;", bg, fg, bd),
          txt
        )
      }
      
      # Una tarjeta por evaluador con sus válvulas a revisar, en lenguaje simple
      tabla_operario_ui <- if (n_tot_v > 0) {
        dnis_ord <- df_f2_ev %>%
          group_by(DNI_k) %>%
          summarise(n = n(), pen = sum(!.cor), .groups = "drop") %>%
          arrange(desc(pen), desc(n))
        tags$div(
          style = "display: flex; flex-direction: column; gap: 12px;",
          lapply(seq_len(nrow(dnis_ord)), function(i) {
            g <- df_f2_ev[df_f2_ev$DNI_k == dnis_ord$DNI_k[i], , drop = FALSE]
            nom <- acortar_ev_f2(g$Evaluador[1])
            lid <- { l_ok <- unique(g$Lider_Ref[!is.na(g$Lider_Ref) & nzchar(g$Lider_Ref)]); if (length(l_ok) > 0) paste(head(l_ok, 2), collapse = " / ") else "Sin programación" }
            n_p <- dnis_ord$pen[i]
            tags$div(
              style = "border: 1px solid #e4e4e7; border-radius: 10px; overflow: hidden; background: #ffffff;",
              tags$div(
                style = "display: flex; align-items: center; justify-content: space-between; gap: 10px; padding: 9px 14px; background: #fafafa; border-bottom: 1px solid #e4e4e7;",
                tags$div(
                  tags$div(style = "font-size: 13px; font-weight: 600; color: #09090b; letter-spacing: -0.01em;", nom),
                  tags$div(style = "font-size: 11px; color: #71717a; margin-top: 1px;", sprintf("DNI %s · Líder: %s", g$DNI[1], lid))
                ),
                if (n_p > 0) {
                  chip_ek(sprintf("%d por corregir", n_p), "#fffbeb", "#b45309", "#fde68a")
                } else {
                  chip_ek("Todo corregido", "#ecfdf5", "#047857", "#a7f3d0")
                }
              ),
              lapply(seq_len(nrow(g)), function(j) {
                r <- g[j, ]
                ub <- as.character(r$`Ubicación`)
                mod_t <- sub("^M([^-]+)-.*$", "\\1", ub)
                tur_t <- sub("^M[^-]+-T([^-]+)-.*$", "\\1", ub)
                val_t <- sub("^.*-V(.+)$", "\\1", ub)
                labor_chip <- if (isTRUE(r$.fl) && isTRUE(r$.fa)) {
                  chip_ek("Flores + Fases", "#f4f4f5", "#3f3f46", "#e4e4e7")
                } else if (isTRUE(r$.fa)) {
                  chip_ek("Fases", "#f5f3ff", "#6d28d9", "#ddd6fe")
                } else {
                  chip_ek("Flores", "#f0f9ff", "#0369a1", "#bae6fd")
                }
                pts_t <- sub("^.*\\((P[^)]*)\\).*$", "\\1", as.character(r$Puntos))
                pts_t <- if (grepl("^P", pts_t)) paste0("Puntos ", pts_t) else ""
                tags$div(
                  style = sprintf("display: grid; grid-template-columns: 210px 1fr auto; gap: 14px; align-items: center; padding: 10px 14px; %s", if (j < nrow(g)) "border-bottom: 1px solid #f4f4f5;" else ""),
                  tags$div(
                    tags$div(style = "font-size: 13px; font-weight: 600; color: #09090b; font-variant-numeric: tabular-nums;",
                             sprintf("Módulo %s · Turno %s · Válvula %s", mod_t, tur_t, val_t)),
                    tags$div(style = "display: flex; align-items: center; gap: 6px; margin-top: 4px;",
                             labor_chip,
                             if (nzchar(pts_t)) tags$span(style = "font-size: 11px; color: #71717a;", pts_t))
                  ),
                  tags$div(style = "font-size: 12px; line-height: 1.45; color: #3f3f46;", r$.msg),
                  if (isTRUE(r$.cor)) chip_ek("Corregido", "#ecfdf5", "#047857", "#a7f3d0") else chip_ek("Por corregir", "#fffbeb", "#b45309", "#fde68a")
                )
              })
            )
          })
        )
      } else NULL
      
      bloque_1 <- construir_bloque_ek(
        num_paso    = "01",
        titulo      = "Qué debe revisar cada evaluador",
        subtitulo   = "Cada fila es una válvula con un posible error de conteo y la razón, en palabras simples",
        dot_color   = if (n_pen > 0L) "#ef4444" else "#10b981",
        total_badge = n_eval_tot,
        kpis        = list(
          list(lbl = "Válvulas a revisar", val = n_tot_v, dot = "#18181b"),
          list(lbl = "Ya corregidas",      val = n_cor,   dot = "#10b981"),
          list(lbl = "Por corregir",       val = n_pen,   dot = "#f97316")
        ),
        tabla_ui  = tabla_operario_ui,
        empty_msg = "Sin errores de conteo o fases por evaluadores en este corte."
      )
      bloque_2 <- NULL
      
      titulo_rep <- "Resumen de Errores · Conteo y Fases"
      resumen_header_txt <- sprintf("%s por revisar · %s corregidas", format(n_pen, big.mark = ","), format(n_cor, big.mark = ","))
    }
    
    showModal(modalDialog(
      title = titulo_rep,
      size = "l",
      easyClose = TRUE,
      tags$div(
        style = "max-height: 74vh; overflow: auto; background: #f4f4f5; padding: 14px; border-radius: 12px;",
        tags$div(
          id = "export_errores_png_card",
          style = "background: #ffffff; padding: 22px 24px; border-radius: 14px; border: 1px solid #e4e4e7; box-shadow: 0 1px 2px rgba(0,0,0,0.04); width: 960px; box-sizing: border-box; margin: 0 auto; font-family: 'Inter', -apple-system, BlinkMacSystemFont, sans-serif; color: #09090b;",
          # Encabezado minimalista estilo Emil Kowalski
          tags$div(
            style = "display: flex; align-items: center; justify-content: space-between; padding-bottom: 16px; border-bottom: 1px solid #e4e4e7;",
            tags$div(
              style = "display: flex; align-items: center; gap: 12px;",
              tags$img(src = "logo_cerro_prieto.png?v=2", style = "height: 32px; width: auto;", onerror = "this.style.display='none';"),
              tags$div(
                tags$div(
                  style = "font-size: 16px; font-weight: 600; color: #09090b; letter-spacing: -0.025em;",
                  titulo_rep
                ),
                tags$div(
                  style = "font-size: 11.5px; color: #71717a; margin-top: 2px;",
                  sprintf("%s · %s · %s", sem_txt, dia_txt, ETIQUETA_ENTORNO_CONTEO)
                )
              )
            ),
            tags$div(
              style = "text-align: right;",
              tags$div(
                style = "display: inline-flex; align-items: center; gap: 6px; padding: 4px 10px; border-radius: 999px; border: 1px solid #e4e4e7; background: #fafafa; font-size: 11.5px; font-weight: 500; color: #18181b; font-variant-numeric: tabular-nums;",
                tags$span(style = sprintf("width: 6px; height: 6px; border-radius: 999px; background: %s; display: inline-block; flex-shrink: 0;", if ((n_eval_tot + n_lider_tot) == 0L) "#10b981" else "#ef4444")),
                resumen_header_txt
              ),
              tags$div(
                style = "font-size: 10.5px; color: #a1a1aa; margin-top: 4px; font-variant-numeric: tabular-nums;",
                ahora_lima
              )
            )
          ),
          # Dos bloques claramente separados: Evaluadores vs Líderes
          bloque_1,
          bloque_2
        )
      ),
      footer = tagList(
        modalButton("Cerrar"),
        tags$button(
          type = "button",
          class = "btn btn-default",
          onclick = sprintf("exportarErroresComoImagen('export_errores_png_card', '%s', true);", fname_png),
          "Copiar imagen"
        ),
        tags$button(
          type = "button",
          class = "btn btn-primary",
          onclick = sprintf("exportarErroresComoImagen('export_errores_png_card', '%s', false);", fname_png),
          "Descargar PNG"
        )
      )
    ))
  }
  
  observeEvent(input$btn_exportar_errores_img_f1, {
    abrir_modal_exportar_errores_png("fase1")
  })
  
  observeEvent(input$btn_exportar_errores_img_f2, {
    abrir_modal_exportar_errores_png("fase2")
  })
  
  # ----------------------------------------------------------------------------
  # ACCIÓN DIRECTA DE CONSOLIDACIÓN EN RDS ESPEJO CON VALIDACIÓN PREVIA ACP
  # Regla ACP antes de pasar a Fase 2:
  #  - Solo debe subir si hay programado y ejecutados en la semana
  #  - 0 Faltantes / Incompletos vencidos (respetando corte horario 5:30 PM Con Equipo / 6:30 PM Sin Equipo)
  #  - 0 Sobrantes hasta hoy inclusive (incluye puntos repetidos)
  #  - 0 Ejecutados sin programación (válvula/variedad o evaluador distinto al asignado)
  #  - 0 Ejecutados de días posteriores a hoy (ej. datos de viernes si hoy es jueves)
  #  - Los que estén Fuera de Fecha se guardan en Datos con Observación = "Fuera de fecha"
  #    y se registran en el Registro de Errores Originales.
  # ----------------------------------------------------------------------------
  ejecutar_consolidacion_directa <- function(forzar_consolidacion = FALSE) {
    df_mapped <- rv$bd_lote_activo
    hay_lote_nuevo <- !is.null(df_mapped) && is.data.frame(df_mapped) && nrow(df_mapped) > 0
    
    # Si no hay filas nuevas pendientes (ej. archivo ya consolidado u operación directa sobre RDS):
    # pasar directo a Fase 2 sobre la semana activa del RDS consolidado (sin tocar nunca detectar_excel_local())
    if (!hay_lote_nuevo) {
      hay_rds_base <- (!is.null(rv_conteo_hist$bd_raw) && nrow(rv_conteo_hist$bd_raw) > 0) ||
                      (!is.null(rv_conteo_hist$data) && nrow(rv_conteo_hist$data) > 0)
      if (!hay_rds_base) {
        session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
        session$sendCustomMessage("showSonnerToast", list(
          type = "warning",
          title = "No hay datos para consolidar",
          description = "Por favor carga un reporte semanal o asegúrate de que la base consolidada tenga registros."
        ))
        return()
      }
      
      # En entorno TEST, si no se ha subido un reporte nuevo, permitir ingreso directo a Fase 2 sin bloqueo;
      # en PROD (o cuando SÍ se sube un reporte nuevo), mantener la validación obligatoria de Fase 1.
      sem_act <- semana_eval_activa()
      val_rds <- tryCatch(validacion_activa_res(), error = function(e) NULL)
      if (isTRUE(ES_ENTORNO_PROD) && !is.null(val_rds) && !isTRUE(val_rds$es_valido) && !isTRUE(forzar_consolidacion)) {
        session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
        n_blq_r <- coalesce(val_rds$n_faltantes, 0L) + coalesce(val_rds$n_sobrantes, 0L) +
                   coalesce(val_rds$n_no_programados, 0L) + coalesce(val_rds$n_futuros, 0L)
        session$sendCustomMessage("showSonnerToast", list(
          type = "warning",
          title = sprintf("Semana %s con %s incidencias pendientes", sem_act, format(n_blq_r, big.mark = ",")),
          description = "Corrige las incidencias en la pestaña Validación antes de pasar a Fase 2."
        ))
        rv$active_tab <- "validacion"
        session$sendCustomMessage("setActiveMainTab", list(tab = "validacion"))
        return()
      }
      
      rv$vista_activa  <- "auditoria_detallada"
      rv_audit$labor   <- "flores"
      rv_audit$subtab  <- "datos"
      rv_audit$alcance <- if (!is.null(rv$fechas_ultimo_archivo) && length(rv$fechas_ultimo_archivo) > 0) "archivo" else "todos"
      session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
      session$sendCustomMessage("showSonnerToast", list(
        type = "success",
        title = sprintf("Base ya consolidada (Sem %s) · Fase 2 activa", sem_act),
        description = if (identical(rv_audit$alcance, "archivo")) {
          sprintf("Mostrando los registros consolidados del archivo subido (%s). Puedes alternar a 'Todos' arriba.",
                  paste(format(rv$fechas_ultimo_archivo, "%d/%m"), collapse = ", "))
        } else {
          "No había filas nuevas por escribir en RDS; se abrió Auditoría Detallada con todos los registros consolidados."
        }
      ))
      return()
    }
    
    tryCatch({
      # Determinar semana del lote cargado
      fechas_lote <- extraer_solo_fecha(df_mapped$Fecha)
      fechas_ok <- fechas_lote[!is.na(fechas_lote)]
      sem_lote <- if (length(fechas_ok) > 0) as.integer(lubridate::isoweek(fechas_ok[1])) else semana_eval_activa()
      
      # 1. Validación previa obligatoria antes de pasar a Fase 2
      #    Valida estrictamente el archivo subido (sus fechas y registros), usando el RDS de la misma semana
      #    como referencia para detectar sobrantes/reevaluaciones y el mapa para ubicación/variedad.
      val_pre <- validar_pre_consolidacion_acp(
        df_c               = df_mapped,
        df_prog_all        = rv_prog$data,
        sem_eval           = sem_lote,
        df_hist_bd         = rv_conteo_hist$bd_raw,
        df_mapa_valvulas   = df_valvulas_mapa_conteo,
        fechas_lote_filtro = unique(fechas_ok)
      )
      
      if (!isTRUE(val_pre$es_valido) && !isTRUE(forzar_consolidacion)) {
        session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
        
        render_mini_blocking_tbl <- function(df_b, max_r = 10) {
          if (is.null(df_b) || nrow(df_b) == 0) return(NULL)
          sub_b <- head(df_b, max_r)
          tags$div(
            class = "dig-modal-mini-scroll",
            style = "max-height: 190px; margin-top: 6px; margin-bottom: 10px;",
            tags$table(
              class = "dig-modal-mini-table",
              tags$thead(tags$tr(lapply(names(sub_b), tags$th))),
              tags$tbody(
                lapply(seq_len(nrow(sub_b)), function(i) {
                  tags$tr(lapply(names(sub_b), function(cn) tags$td(as.character(sub_b[[cn]][i]))))
                })
              )
            )
          )
        }
        
        showModal(modalDialog(
          title = sprintf("Validación Previa a Consolidación · Semana %d", val_pre$sem_eval),
          size = "l",
          easyClose = TRUE,
          tags$div(
            class = "dig-modal-body",
            tags$div(
              class = "dig-modal-banner is-alta",
              tags$div(
                class = "dig-modal-banner-left",
                tags$span(class = "dig-modal-banner-dot is-alta"),
                tags$div(
                  tags$div(class = "dig-modal-banner-title", "No se puede consolidar a la Fase 2 con incidencias pendientes"),
                  tags$div(
                    class = "dig-modal-banner-sub",
                    sprintf("Regla ACP (%s): Solo se consolida con 0 faltantes vencidos, 0 sobrantes, 0 errores de ubicación/variedad/sin prog. y 0 datos posteriores a hoy (%s). Eval. No Asignado no bloquea y se registra al Líder.", val_pre$corte_txt, val_pre$hoy_txt)
                  )
                )
              ),
              tags$span(class = "dig-modal-sev-badge is-alta", "Bloqueado")
            ),
            tags$div(
              class = "dig-modal-kpis",
              tags$div(
                class = "dig-modal-kpi",
                tags$span(class = "dig-modal-kpi-lbl", "Programadas exigibles"),
                tags$span(class = "dig-modal-kpi-val", format(val_pre$n_programados_hasta_hoy, big.mark = ",")),
                tags$span(class = "dig-modal-kpi-sub", paste0(format(val_pre$n_ejecutados, big.mark = ","), " puntos en lote"))
              ),
              tags$div(
                class = paste0("dig-modal-kpi", if (val_pre$n_faltantes > 0) " is-alert" else ""),
                tags$span(class = "dig-modal-kpi-lbl", "Faltantes / Incompletas"),
                tags$span(class = "dig-modal-kpi-val", style = if (val_pre$n_faltantes > 0) "color:#DC2626;" else "color:#059669;", format(val_pre$n_faltantes, big.mark = ",")),
                tags$span(class = "dig-modal-kpi-sub", if (val_pre$n_faltantes > 0) "Debe ser 0 para consolidar" else "0 faltantes (OK)")
              ),
              tags$div(
                class = paste0("dig-modal-kpi", if (coalesce(val_pre$n_sobrantes, 0L) > 0) " is-alert" else ""),
                tags$span(class = "dig-modal-kpi-lbl", "Sobrantes (> prog.)"),
                tags$span(class = "dig-modal-kpi-val", style = if (coalesce(val_pre$n_sobrantes, 0L) > 0) "color:#D97706;" else "color:#059669;", format(coalesce(val_pre$n_sobrantes, 0L), big.mark = ",")),
                tags$span(class = "dig-modal-kpi-sub", if (coalesce(val_pre$n_sobrantes, 0L) > 0) "Debe ser 0 para consolidar" else "0 sobrantes (OK)")
              ),
              tags$div(
                class = paste0("dig-modal-kpi", if (val_pre$n_no_programados > 0) " is-alert" else ""),
                tags$span(class = "dig-modal-kpi-lbl", "Sin Programación"),
                tags$span(class = "dig-modal-kpi-val", style = if (val_pre$n_no_programados > 0) "color:#DC2626;" else "color:#059669;", format(val_pre$n_no_programados, big.mark = ",")),
                tags$span(class = "dig-modal-kpi-sub", if (val_pre$n_no_programados > 0) "Válvula o evaluador sin prog." else "0 sin programación (OK)")
              ),
              tags$div(
                class = paste0("dig-modal-kpi", if (val_pre$n_futuros > 0) " is-alert" else ""),
                tags$span(class = "dig-modal-kpi-lbl", "Día Posterior a Hoy"),
                tags$span(class = "dig-modal-kpi-val", style = if (val_pre$n_futuros > 0) "color:#DC2626;" else "color:#059669;", format(val_pre$n_futuros, big.mark = ",")),
                tags$span(class = "dig-modal-kpi-sub", if (val_pre$n_futuros > 0) paste0("Datos > ", val_pre$hoy_txt) else "Solo hasta hoy (OK)")
              )
            ),
            if (val_pre$n_futuros > 0) {
              tags$div(
                class = "dig-modal-mini-wrap",
                tags$div(class = "dig-modal-mini-title", style = "color:#B91C1C; font-weight:700;",
                         sprintf("Registros con fecha o programación posterior a hoy (%d encontrados — ej. Viernes):", val_pre$n_futuros)),
                render_mini_blocking_tbl(val_pre$df_futuros)
              )
            },
            if (val_pre$n_no_programados > 0) {
              tags$div(
                class = "dig-modal-mini-wrap",
                tags$div(class = "dig-modal-mini-title", style = "color:#B91C1C; font-weight:700;",
                         sprintf("Registros ejecutados sin programación (%d encontrados):", val_pre$n_no_programados)),
                render_mini_blocking_tbl(val_pre$df_no_programados)
              )
            },
            if (coalesce(val_pre$n_sobrantes, 0L) > 0) {
              tags$div(
                class = "dig-modal-mini-wrap",
                tags$div(class = "dig-modal-mini-title", style = "color:#B45309; font-weight:700;",
                         sprintf("Válvulas con puntos sobrantes sobre la programación (%d encontradas, mostrando primeras 10):", val_pre$n_sobrantes)),
                render_mini_blocking_tbl(val_pre$df_sobrantes)
              )
            },
            if (val_pre$n_faltantes > 0) {
              tags$div(
                class = "dig-modal-mini-wrap",
                tags$div(class = "dig-modal-mini-title", style = "color:#B45309; font-weight:700;",
                         sprintf("Válvulas programadas hasta hoy que están Faltantes o Incompletas (%d encontradas, mostrando primeras 10):", val_pre$n_faltantes)),
                render_mini_blocking_tbl(val_pre$df_faltantes)
              )
            }
          ),
          footer = tagList(
            if (val_pre$n_faltantes > 0) {
              actionButton("btn_ir_a_faltantes_modal", "Ver Faltantes", class = "btn btn-default")
            },
            if (coalesce(val_pre$n_sobrantes, 0L) > 0) {
              actionButton("btn_ir_a_sobrantes_modal", "Ver Sobrantes", class = "btn btn-default")
            },
            if (val_pre$n_no_programados > 0 && "Categoría Error" %in% names(val_pre$df_no_programados) && any(val_pre$df_no_programados$`Categoría Error` == "Evaluador Sin Programación")) {
              actionButton("btn_ir_a_eval_no_asig_modal", "Ver Eval. No Asignado", class = "btn btn-default")
            },
            if (val_pre$n_futuros > 0 || (val_pre$n_no_programados > 0 && (!"Categoría Error" %in% names(val_pre$df_no_programados) || any(val_pre$df_no_programados$`Categoría Error` != "Evaluador Sin Programación")))) {
              actionButton("btn_ir_a_valv_futuro_modal", "Ver Válvula sin Prog. / Futuro", class = "btn btn-default")
            },
            if (!ES_ENTORNO_PROD) {
              actionButton("btn_forzar_consolidar_test", "Continuar a Fase 2 (Modo Test)", class = "btn btn-default",
                           title = "Disponible solo en entorno TEST para auditar y editar errores en Fase 2 aunque existan faltantes")
            },
            modalButton("Cerrar")
          )
        ))
        return()
      }
      
      session$sendCustomMessage("setConsolidarLoadingState", list(
        loading = TRUE,
        title = sprintf("Consolidando en RDS Espejo (%s)...", ETIQUETA_ENTORNO_CONTEO),
        step = sprintf("Marcando fuera de fecha, registrando errores y actualizando %s...", NOMBRE_RDS_ACTIVO)
      ))
      
      # 2. Marcar los registros Fuera de Fecha en Datos con Observación = "Fuera de fecha"
      df_ff_lote <- tryCatch(datos_fuera_fecha(), error = function(e) tibble())
      res_ff <- marcar_fuera_fecha_en_bd(df_mapped, df_ff_lote)
      df_mapped <- res_ff$df_bd
      rv$bd_lote_activo <- df_mapped
      rv$processed_data <- normalizar_conteo_bd(df_mapped)
      
      # 3. Guardar todos los errores originales (Fuera de Fecha, Digitación, Mala Evaluación, Duplicidad, No Programados) en el Registro de Errores
      err_orig_lote <- capturar_errores_originales_lote(
        df_bd            = df_mapped,
        prog_data        = rv_prog$data,
        df_ff            = df_ff_lote,
        df_hist          = hist_ref_auditoria(),
        umbral_mala_eval = rv_audit$umbral_mala_eval
      )
      if (nrow(err_orig_lote) > 0) {
        rv_errores_originales(registrar_lote_errores_originales(rv_errores_originales(), err_orig_lote, es_correccion = FALSE))
      }
      
      # 3B. Registrar Eval. No Asignado como error de Mala Programación atribuido al Líder de Módulo (NO bloquea consolidación)
      n_err_lider <- 0L
      if (!is.null(val_pre$df_eval_no_asignado) && nrow(val_pre$df_eval_no_asignado) > 0) {
        df_ena <- val_pre$df_eval_no_asignado
        ahora_l_txt <- format(lubridate::now(tzone = "America/Lima"), "%Y-%m-%d %H:%M:%S")
        entries_lider <- lapply(seq_len(nrow(df_ena)), function(i) {
          lider_nom <- coalesce(as.character(df_ena$`Líder Módulo`[i]), "No asignado")
          f_d <- extraer_solo_fecha(df_ena$`Fecha Evaluación`[i])
          pto_i <- suppressWarnings(as.integer(df_ena$Punto[i]))
          lab_i <- as.character(df_ena$Labor[i])
          mod_i <- as.character(df_ena$Módulo[i])
          tur_i <- suppressWarnings(as.numeric(df_ena$Turno[i]))
          val_i <- suppressWarnings(as.numeric(df_ena$Válvula[i]))
          var_i <- as.character(df_ena$Variedad[i])
          ev_nom <- as.character(df_ena$Evaluador[i])
          ev_dni <- as.character(df_ena$DNI[i])
          mot_i  <- as.character(df_ena$`Motivo Error`[i])
          
          tibble(
            ID_Error               = generar_id_error_unico(sem_lote, mod_i, tur_i, val_i, pto_i, lab_i, paste0("LIDER_", gsub("\\s+", "_", lider_nom)), "Mala Programación (Líder)"),
            Fecha_Hora_Registro    = ahora_l_txt,
            Semana_Num             = as.integer(sem_lote),
            Semana                 = paste0("Sem ", sem_lote),
            Fecha                  = ifelse(!is.na(f_d), format(f_d, "%Y-%m-%d"), as.character(df_ena$`Fecha Evaluación`[i])),
            DNI                    = paste0("LIDER:", lider_nom),
            Nombres                = paste0("LÍDER: ", lider_nom),
            Modulo                 = mod_i,
            Turno                  = tur_i,
            Valvula                = val_i,
            VARIEDAD               = var_i,
            Punto                  = pto_i,
            Labor                  = lab_i,
            Categoria_Error        = "Mala Programación (Líder)",
            Severidad              = "Media",
            Detalle_Error_Original = paste0(mot_i, " · Evaluó: ", ev_nom, " (DNI ", ev_dni, ")"),
            Valores_Originales     = paste0("Programado a: ", df_ena$`Responsable Programado`[i]),
            Valores_Corregidos     = paste0("Ejecutado por: ", ev_nom),
            Observacion_Datos      = "Mala programación (Líder)",
            Estado_Error           = "Registrado al consolidar (Líder)"
          )
        })
        df_err_lider <- bind_rows(entries_lider)
        if (nrow(df_err_lider) > 0) {
          n_err_lider <- nrow(df_err_lider)
          rv_errores_originales(registrar_lote_errores_originales(rv_errores_originales(), df_err_lider, es_correccion = FALSE, guardar_disco = TRUE))
        }
      }
      # Asegurar persistencia en disco de los errores corregidos en memoria durante Fase 1 ahora que pasó Consolidar
      if (nrow(rv_errores_originales()) > 0) {
        guardar_registro_errores_rds(rv_errores_originales())
      }
      
      # 4. Analizar duplicados vs registros nuevos contra el RDS espejo
      base_ref <- if (!is.null(rv_conteo_hist$bd_raw) && nrow(rv_conteo_hist$bd_raw) > 0) rv_conteo_hist$bd_raw else rv_conteo_hist$data
      analisis <- analizar_conteo_para_consolidar(df_mapped, base_ref)
      rv_consolidacion$analisis <- analisis
      rv_consolidacion$df_nuevas <- analisis$filas_nuevas
      rv_consolidacion$df_lote_mapped <- df_mapped
      rv_consolidacion$n_pendientes_nuevas <- analisis$n_nuevas
      rv_consolidacion$n_pendientes_existentes <- analisis$n_duplicadas
      rv_consolidacion$pendiente_excel <- (analisis$total_filas > 0)
      rv_consolidacion$excel_guardado <- FALSE
      
      # 5. Actualizar el RDS espejo (usando reemplazar para asegurar que las observaciones "Fuera de fecha" queden guardadas)
      if (nrow(df_mapped) > 0) {
        res_rds <- consolidar_en_rds_espejo(df_mapped, modo_duplicados = "reemplazar", access_token = rv_auth$access_token)
        if (isTRUE(res_rds$success)) {
          rv_conteo_hist$bd_raw <- res_rds$df_bd_actualizado
          rv_conteo_hist$data <- res_rds$df_std_actualizado
          rv_conteo_hist$ultima_sync <- Sys.time()
        }
      }
      
      # 6. Pasar inmediatamente a la vista de Auditoría Detallada (Fase 2)
      rv$vista_activa <- "auditoria_detallada"
      rv_audit$labor  <- "flores"
      rv_audit$subtab <- "datos"
      rv_audit$alcance <- if (!is.null(rv$bd_lote_activo) && nrow(rv$bd_lote_activo) > 0) "archivo" else "todos"
      
      session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
      
      obs_ff_msg <- if (res_ff$n_marcadas > 0) {
        sprintf(" · %d reg. marcados con observación 'Fuera de fecha'", res_ff$n_marcadas)
      } else ""
      obs_lid_msg <- if (n_err_lider > 0) {
        sprintf(" · %d mala prog. (Líder)", n_err_lider)
      } else ""
      
      session$sendCustomMessage("showSonnerToast", list(
        type = "success",
        title = sprintf("Consolidado en %s · Fase 2 activa", NOMBRE_RDS_ACTIVO),
        description = sprintf("Nuevas: %s | Actualizadas: %s%s%s | Errores registrados en historial: %s.",
                              format(analisis$n_nuevas, big.mark = ","),
                              format(analisis$n_duplicadas, big.mark = ","),
                              obs_ff_msg,
                              obs_lid_msg,
                              format(nrow(err_orig_lote) + n_err_lider, big.mark = ","))
      ))
    }, error = function(e) {
      session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
      session$sendCustomMessage("showSonnerToast", list(
        type = "error",
        title = "Error al consolidar en RDS",
        description = as.character(e$message)
      ))
    })
  }
  
  ir_a_validacion_subtab <- function(sub) {
    session$sendCustomMessage("closeNativeModal", list())
    removeModal()
    rv$active_tab <- "validacion"
    rv$validacion_subtab <- sub
    session$sendCustomMessage("setActiveMainTab", list(tab = "validacion"))
  }
  
  observeEvent(input$btn_ir_a_faltantes_modal,    { ir_a_validacion_subtab("faltante") })
  observeEvent(input$btn_ir_a_sobrantes_modal,    { ir_a_validacion_subtab("sobrante") })
  observeEvent(input$btn_ir_a_eval_no_asig_modal, { ir_a_validacion_subtab("eval_no_asignado") })
  observeEvent(input$btn_ir_a_valv_futuro_modal,  { ir_a_validacion_subtab("valv_futuro") })
  
  observeEvent(input$btn_val_subtab_faltante,     { rv$validacion_subtab <- "faltante" })
  observeEvent(input$btn_val_subtab_sobrante,     { rv$validacion_subtab <- "sobrante" })
  observeEvent(input$btn_val_subtab_eval_no_asig, { rv$validacion_subtab <- "eval_no_asignado" })
  observeEvent(input$btn_val_subtab_valv_futuro,  { rv$validacion_subtab <- "valv_futuro" })
  observeEvent(input$btn_val_subtab_fuera_fecha,  { rv$validacion_subtab <- "fuera_fecha" })
  observeEvent(input$btn_val_subtab_resumen_f1,   { rv$validacion_subtab <- "resumen_f1" })
  
  observeEvent(input$btn_val_alcance_archivo,     { rv$validacion_alcance <- "archivo" })
  observeEvent(input$btn_val_alcance_semana,      { rv$validacion_alcance <- "semana" })
  observeEvent(input$btn_ff_alcance_archivo,      { rv$validacion_alcance <- "archivo" })
  observeEvent(input$btn_ff_alcance_semana,       { rv$validacion_alcance <- "semana" })
  observeEvent(input$btn_err_alcance_archivo,     { rv$validacion_alcance <- "archivo" })
  observeEvent(input$btn_err_alcance_semana,      { rv$validacion_alcance <- "semana" })
  observeEvent(input$btn_datos_alcance_archivo,   { rv$datos_alcance <- "archivo" })
  observeEvent(input$btn_datos_alcance_todo,      { rv$datos_alcance <- "todo" })
  
  observeEvent(input$btn_forzar_consolidar_test, {
    session$sendCustomMessage("closeNativeModal", list())
    removeModal()
    ejecutar_consolidacion_directa(forzar_consolidacion = TRUE)
  })
  
  observeEvent(input$btn_abrir_modal_consolidar, {
    ejecutar_consolidacion_directa()
  })
  
  observeEvent(input$btn_abrir_modal_consolidar_tb, {
    ejecutar_consolidacion_directa()
  })
  
  # ----------------------------------------------------------------------------
  # PASO FINAL (FASE 2): VOLCADO DEFINITIVO AL EXCEL DESTINO + ESPEJO RDS
  # ----------------------------------------------------------------------------
  observeEvent(input$btn_abrir_modal_volcar_excel, {
    df_lote <- rv_consolidacion$df_lote_mapped
    if (is.null(df_lote) || nrow(df_lote) == 0) {
      df_sub <- rv$raw_data
      if (!is.null(df_sub) && nrow(df_sub) > 0) {
        df_lote <- mapear_reporte_a_bd_acp(df_sub)
        rv_consolidacion$df_lote_mapped <- df_lote
      }
    }
    
    n_tot   <- if (!is.null(df_lote)) nrow(df_lote) else 0L
    n_nuev  <- coalesce(rv_consolidacion$n_pendientes_nuevas, 0L)
    n_exist <- coalesce(rv_consolidacion$n_pendientes_existentes, 0L)
    tiene_g <- dir.exists(DIR_CONTEO_DRIVE_G)
    tiene_auth_drive <- isTRUE(rv_auth$authenticated) && !is.null(rv_auth$access_token) && nzchar(rv_auth$access_token)
    token_por_expirar <- tiene_auth_drive && !is.null(rv_auth$expires_at) && Sys.time() > (rv_auth$expires_at - 120)
    
    showModal(modalDialog(
      title = sprintf("Guardar en %s (%s)", NOMBRE_EXCEL_ACTIVO, ETIQUETA_ENTORNO_CONTEO),
      size = "m",
      easyClose = TRUE,
      tags$div(
        class = "final-excel-modal-body",
        tags$div(
          class = "final-excel-env-banner",
          tags$div(tags$strong("Entorno activo: "), tags$span(class = paste0("final-env-pill ", if (ES_ENTORNO_PROD) "is-prod" else "is-test"), ETIQUETA_ENTORNO_CONTEO)),
          tags$div(tags$strong("Excel destino: "), tags$code(NOMBRE_EXCEL_ACTIVO)),
          tags$div(tags$strong("Espejo RDS: "), tags$code(NOMBRE_RDS_ACTIVO)),
          if (tiene_auth_drive) {
            tags$div(tags$strong("Cuenta Google: "), tags$span(style = "color:#047857; font-weight:600;", rv_auth$email))
          }
        ),
        tags$div(
          class = "final-excel-stats-grid",
          tags$div(class = "final-stat-box", tags$span(class = "final-stat-lbl", "Filas en lote"), tags$strong(format(n_tot, big.mark = ","))),
          tags$div(class = "final-stat-box is-new", tags$span(class = "final-stat-lbl", "Nuevas a anexar"), tags$strong(format(n_nuev, big.mark = ","))),
          tags$div(class = "final-stat-box is-exist", tags$span(class = "final-stat-lbl", "Ya existentes en BD"), tags$strong(format(n_exist, big.mark = ",")))
        ),
        radioButtons(
          "modo_volcado_excel_final",
          label = "¿Cómo gestionar filas cuya clave ya existe en la BD?",
          choices = c(
            "Solo anexar filas nuevas (mantener existentes intactas)" = "omitir",
            "Anexar nuevas y reemplazar filas existentes con los datos actuales" = "reemplazar"
          ),
          selected = if (n_nuev == 0 && n_exist > 0) "reemplazar" else "omitir",
          width = "100%"
        ),
        if (!tiene_g && tiene_auth_drive && !token_por_expirar) {
          tags$div(
            class = "final-excel-local-note",
            sprintf("Guardado directo en Google Drive autenticado como %s: actualizará %s (hoja BD) y %s directamente en la nube.", rv_auth$email, NOMBRE_EXCEL_ACTIVO, NOMBRE_RDS_ACTIVO)
          )
        } else if (!tiene_g && (!tiene_auth_drive || token_por_expirar)) {
          tags$div(
            class = "final-excel-cloud-note",
            "Tu sesión de Google Drive no está activa o está por expirar. Haz clic en ",
            tags$a(href = "javascript:void(0);", onclick = "iniciarLoginGoogleACP(false);", style = "font-weight:600; text-decoration:underline; color:#92400E;", "Renovar sesión Google (@acpagro.com)"),
            " para guardar directo en Drive, o usa 'Descargar BD (.xlsx)'."
          )
        } else {
          tags$div(
            class = "final-excel-local-note",
            sprintf("Esta operación escribirá al final sobre %s (hoja BD) y mantendrá %s sincronizado como espejo.", NOMBRE_EXCEL_ACTIVO, NOMBRE_RDS_ACTIVO)
          )
        }
      ),
      footer = tagList(
        downloadButton("btn_descargar_bd_consolidada", label = "Descargar BD (.xlsx)", class = "btn btn-default"),
        modalButton("Cancelar"),
        actionButton(
          "btn_confirmar_volcar_excel",
          label = sprintf("Confirmar y Guardar (%s)", ETIQUETA_ENTORNO_CONTEO),
          class = "btn btn-success"
        )
      )
    ))
  })
  
  observeEvent(input$btn_confirmar_volcar_excel, {
    session$sendCustomMessage("closeNativeModal", list())
    removeModal()
    df_lote <- rv_consolidacion$df_lote_mapped
    modo_sel <- if (!is.null(input$modo_volcado_excel_final)) input$modo_volcado_excel_final else "omitir"
    
    if (is.null(df_lote) || nrow(df_lote) == 0) {
      session$sendCustomMessage("showSonnerToast", list(
        type = "warning",
        title = "Sin lote pendiente",
        description = "No hay registros cargados en el lote actual para volcar al Excel."
      ))
      return()
    }
    
    session$sendCustomMessage("setConsolidarLoadingState", list(
      loading = TRUE,
      title = sprintf("Guardando Paso Final en %s...", ETIQUETA_ENTORNO_CONTEO),
      step = sprintf("Escribiendo cambios en %s y sincronizando %s...", NOMBRE_EXCEL_ACTIVO, NOMBRE_RDS_ACTIVO)
    ))
    
    tryCatch({
      res <- volcar_cambios_a_excel_final(
        df_lote         = df_lote,
        modo_duplicados = modo_sel,
        ruta_destino    = RUTA_CONTEO_EXCEL_ACTIVO,
        access_token    = rv_auth$access_token
      )
      
      if (isTRUE(res$success)) {
        if (!is.null(res$df_bd_actualizado))  rv_conteo_hist$bd_raw <- res$df_bd_actualizado
        if (!is.null(res$df_std_actualizado)) rv_conteo_hist$data   <- res$df_std_actualizado
        rv_conteo_hist$ultima_sync <- Sys.time()
        rv_consolidacion$excel_guardado <- TRUE
        rv_consolidacion$cambios_sin_volcar <- 0L
        rv_consolidacion$pendiente_excel <- FALSE
        rv_consolidacion$n_pendientes_nuevas <- 0L
      }
      
      session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
      
      if (isTRUE(res$subido_a_drive)) {
        session$sendCustomMessage("showSonnerToast", list(
          type = "success",
          title = sprintf("¡%s guardado en Google Drive!", NOMBRE_EXCEL_ACTIVO),
          description = sprintf("Subido como %s | Anexadas: %s | Reemplazadas: %s | Espejo %s sincronizado en Drive.",
                                coalesce(rv_auth$email, "usuario"),
                                format(res$n_agregadas, big.mark = ","),
                                format(res$n_reemplazadas, big.mark = ","),
                                NOMBRE_RDS_ACTIVO)
        ))
      } else if (isTRUE(res$modo_nube)) {
        session$sendCustomMessage("showSonnerToast", list(
          type = "warning",
          title = "Guardado solo en sesión (falta token Drive)",
          description = res$message
        ))
      } else if (isTRUE(res$sin_cambios_excel)) {
        session$sendCustomMessage("showSonnerToast", list(
          type = "info",
          title = "Excel ya estaba al día",
          description = res$message
        ))
      } else {
        session$sendCustomMessage("showSonnerToast", list(
          type = "success",
          title = sprintf("¡%s actualizado!", NOMBRE_EXCEL_ACTIVO),
          description = sprintf("Anexadas: %s | Reemplazadas: %s | Total en BD: %s filas. Espejo %s sincronizado.",
                                format(res$n_agregadas, big.mark = ","),
                                format(res$n_reemplazadas, big.mark = ","),
                                format(res$total_acumulado, big.mark = ","),
                                NOMBRE_RDS_ACTIVO)
        ))
      }
    }, error = function(e) {
      session$sendCustomMessage("setConsolidarLoadingState", list(loading = FALSE))
      session$sendCustomMessage("showSonnerToast", list(
        type = "error",
        title = "Error al guardar en Excel",
        description = as.character(e$message)
      ))
    })
  })
  
  output$btn_descargar_bd_consolidada <- downloadHandler(
    filename = function() {
      paste0(tools::file_path_sans_ext(NOMBRE_EXCEL_ACTIVO), "_BD_", format(Sys.Date(), "%Y%m%d"), ".xlsx")
    },
    content = function(file) {
      df_out <- if (!is.null(rv_conteo_hist$bd_raw) && nrow(rv_conteo_hist$bd_raw) > 0) {
        rv_conteo_hist$bd_raw
      } else {
        cargar_bd_espejo_rds(forzar_descarga = FALSE)
      }
      req(df_out)
      writexl::write_xlsx(list(BD = df_out), path = file)
    }
  )
  
  # Navegación en Vista 2 (Auditoría Detallada)
  observeEvent(input$btn_volver_general, {
    rv$vista_activa <- "general"
  })
  
  observe({
    is_audit <- identical(rv$vista_activa, "auditoria_detallada")
    session$sendCustomMessage("toggleAuditViewClass", list(isAudit = is_audit))
  })
  
  observeEvent(input$btn_audit_labor_flores, {
    rv_audit$labor <- "flores"
    if (!rv_audit$subtab %in% c("datos", "digitacion", "mala_eval", "duplicidad", "noprog")) {
      rv_audit$subtab <- "datos"
    }
  })
  
  observeEvent(input$btn_audit_labor_fases, {
    rv_audit$labor <- "fases"
    if (!rv_audit$subtab %in% c("datos", "digitacion", "mala_eval", "duplicidad", "noprog")) {
      rv_audit$subtab <- "datos"
    }
  })
  
  observeEvent(input$btn_audit_labor_evaluadores, {
    rv_audit$labor <- "evaluadores"
    if (!rv_audit$subtab %in% c("resumen_evals", "registro_originales", "ranking")) {
      rv_audit$subtab <- "resumen_evals"
    }
  })
  
  observeEvent(input$btn_audit_labor_resumen_errores, {
    rv_audit$labor  <- "resumen_errores"
    rv_audit$subtab <- "resumen_errores"
  })
  
  observeEvent(input$res_err_labor_sel, {
    v <- as.character(input$res_err_labor_sel)[1]
    if (v %in% c("todos", "flores", "fases")) rv_audit$res_labor <- v
  })
  
  observeEvent(input$btn_audit_subtab_datos, {
    rv_audit$subtab <- "datos"
  })
  
  observeEvent(input$btn_audit_subtab_digitacion, {
    rv_audit$subtab <- "digitacion"
  })
  
  observeEvent(input$btn_audit_subtab_mala_eval, {
    rv_audit$subtab <- "mala_eval"
  })
  
  observeEvent(input$mala_eval_umbral_sel, {
    val_u <- suppressWarnings(as.numeric(input$mala_eval_umbral_sel))
    if (!is.na(val_u) && val_u %in% c(20, 30, 40, 50)) {
      rv_audit$umbral_mala_eval <- val_u
    }
  })
  
  observeEvent(input$btn_audit_subtab_duplicidad, {
    rv_audit$subtab <- "duplicidad"
  })
  
  observeEvent(input$btn_audit_subtab_resumen_err, {
    rv_audit$subtab <- "resumen_errores"
  })
  
  observeEvent(input$btn_evals_subtab_resumen, {
    rv_audit$subtab <- "resumen_evals"
  })
  
  observeEvent(input$btn_evals_subtab_registro, {
    rv_audit$subtab <- "registro_originales"
  })
  
  observeEvent(input$btn_evals_subtab_ranking, {
    rv_audit$subtab <- "ranking"
  })
  
  observeEvent(input$btn_audit_alcance_archivo, {
    rv_audit$alcance <- "archivo"
  })
  
  observeEvent(input$btn_audit_alcance_todos, {
    rv_audit$alcance <- "todos"
  })
  
  # ----------------------------------------------------------------------------
  # DATASETS ESPECIALIZADOS PARA AUDITORÍA: CONTEO (FLORES) Y FASES
  # ----------------------------------------------------------------------------
  datos_bd_completa <- reactive({
    df_lote <- NULL
    if (!is.null(rv$bd_lote_activo) && is.data.frame(rv$bd_lote_activo) && nrow(rv$bd_lote_activo) > 0) {
      df_lote <- rv$bd_lote_activo
    } else if (!is.null(rv$raw_data) && is.data.frame(rv$raw_data) && nrow(rv$raw_data) > 0) {
      df_mapped <- mapear_reporte_a_bd_acp(rv$raw_data)
      if (nrow(df_mapped) > 0) df_lote <- df_mapped
    }
    
    df_hist_bd <- NULL
    if (!is.null(rv_conteo_hist$bd_raw) && is.data.frame(rv_conteo_hist$bd_raw) && nrow(rv_conteo_hist$bd_raw) > 0) {
      df_h <- rv_conteo_hist$bd_raw
      sem_sel <- input$filtro_master_semana
      if (!is.null(sem_sel) && nzchar(sem_sel) && sem_sel != "todas") {
        sem_v <- suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(df_h$Semana))))
        df_h <- df_h[which(sem_v == as.integer(sem_sel)), , drop = FALSE]
      }
      if (nrow(df_h) > 0) df_hist_bd <- df_h
    }
    
    if (!is.null(df_lote) && !is.null(df_hist_bd)) {
      df_lote_al <- alinear_esquema_bd(df_lote, df_hist_bd)
      k_lote <- clave_fusion_conteo(df_lote_al)
      k_hist <- clave_fusion_conteo(df_hist_bd)
      return(bind_rows(df_lote_al, df_hist_bd[!(k_hist %in% k_lote), , drop = FALSE]))
    }
    if (!is.null(df_lote)) return(df_lote)
    if (!is.null(df_hist_bd)) return(df_hist_bd)
    
    if (!is.null(rv_conteo_hist$data) && nrow(rv_conteo_hist$data) > 0) {
      return(mapear_reporte_a_bd_acp(rv_conteo_hist$data))
    }
    
    req(conteo_consolidado_activo())
    mapear_reporte_a_bd_acp(conteo_consolidado_activo())
  })
  
  aplicar_filtros_bd_f2 <- function(df) {
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(tibble())
    
    col_mod <- names(df)[grepl("^modul", names(df), ignore.case = TRUE)][1]
    if (!is.na(col_mod) && !is.null(input$filtro_master_modulo) && nzchar(input$filtro_master_modulo)) {
      df <- df[which(as.character(df[[col_mod]]) == input$filtro_master_modulo), , drop = FALSE]
    }
    
    col_tur <- names(df)[grepl("^turn", names(df), ignore.case = TRUE)][1]
    if (!is.na(col_tur) && !is.null(input$filtro_master_turno) && nzchar(input$filtro_master_turno)) {
      df <- df[which(sub("\\.0+$", "", trimws(as.character(df[[col_tur]]))) == input$filtro_master_turno), , drop = FALSE]
    }
    
    col_valv <- names(df)[grepl("^v[aá]lv", names(df), ignore.case = TRUE)][1]
    if (!is.na(col_valv) && !is.null(input$filtro_master_valvula) && nzchar(input$filtro_master_valvula)) {
      df <- df[which(sub("\\.0+$", "", trimws(as.character(df[[col_valv]]))) == input$filtro_master_valvula), , drop = FALSE]
    }
    
    col_nom <- names(df)[grepl("^nom", names(df), ignore.case = TRUE)][1]
    col_dni <- names(df)[grepl("^dni", names(df), ignore.case = TRUE)][1]
    if (!is.null(input$filtro_master_trabajador) && nzchar(input$filtro_master_trabajador)) {
      val <- input$filtro_master_trabajador
      es_match <- (as.character(df[[col_nom]]) == val) | (as.character(df[[col_dni]]) == val)
      df <- df[which(es_match), , drop = FALSE]
    }
    
    df
  }
  
  has_archivo_f2 <- reactive({
    length(fechas_audit_archivo()) > 0
  })
  
  fechas_audit_archivo <- reactive({
    fs <- fechas_archivo_subido()
    if (length(fs) > 0) return(fs)
    if (!is.null(rv$fechas_ultimo_archivo) && length(rv$fechas_ultimo_archivo) > 0) {
      return(as.Date(rv$fechas_ultimo_archivo))
    }
    as.Date(character(0))
  })
  
  es_audit_archivo_activo <- reactive({
    has_archivo_f2() && identical(rv_audit$alcance, "archivo")
  })
  
  datos_eval_lote_filtrado <- reactive({
    if (!is.null(rv$bd_lote_activo) && is.data.frame(rv$bd_lote_activo) && nrow(rv$bd_lote_activo) > 0) {
      return(aplicar_filtros_bd_f2(rv$bd_lote_activo))
    }
    fs_arch <- fechas_audit_archivo()
    if (length(fs_arch) > 0) {
      df_all <- datos_eval_todos_filtrado()
      if (nrow(df_all) > 0 && "Fecha" %in% names(df_all)) {
        f_d <- extraer_solo_fecha(df_all$Fecha)
        return(df_all[!is.na(f_d) & (f_d %in% fs_arch), , drop = FALSE])
      }
    }
    tibble()
  })
  
  datos_eval_todos_filtrado <- reactive({
    aplicar_filtros_bd_f2(datos_bd_completa())
  })
  
  datos_eval_filtrado <- reactive({
    if (es_audit_archivo_activo()) {
      datos_eval_lote_filtrado()
    } else {
      datos_eval_todos_filtrado()
    }
  })
  
  datos_registro_errores_audit <- reactive({
    df_reg <- datos_registro_errores_filtrado()
    if (es_audit_archivo_activo() && !is.null(df_reg) && nrow(df_reg) > 0) {
      fechas_l <- fechas_audit_archivo()
      if (length(fechas_l) > 0 && "Fecha" %in% names(df_reg)) {
        f_reg <- extraer_solo_fecha(df_reg$Fecha)
        df_reg <- df_reg[!is.na(f_reg) & (f_reg %in% fechas_l), , drop = FALSE]
      }
    }
    df_reg
  })
  
  datos_fuera_fecha_audit <- reactive({
    df_ff <- datos_fuera_fecha()
    if (is.null(df_ff) || nrow(df_ff) == 0) return(df_ff)
    if (es_audit_archivo_activo()) {
      fechas_l <- fechas_audit_archivo()
      col_f <- intersect(c("Fecha Evaluación", "Fecha", "Fecha_Evaluacion"), names(df_ff))[1]
      if (length(fechas_l) > 0 && !is.na(col_f)) {
        f_ff <- extraer_solo_fecha(df_ff[[col_f]])
        df_ff <- df_ff[!is.na(f_ff) & (f_ff %in% fechas_l), , drop = FALSE]
      }
    }
    df_ff
  })
  
  # FLORES (CONTEO)
  datos_flores_raw <- reactive({
    req(datos_eval_filtrado())
    df <- datos_eval_filtrado()
    col_lab <- names(df)[grepl("^tipo.*eval|^evalua", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
    if (is.na(col_lab)) return(tibble())
    df[grepl("flores", df[[col_lab]], ignore.case = TRUE), , drop = FALSE]
  })
  
  datos_flores_bd <- reactive({
    df <- datos_flores_raw()
    if (nrow(df) == 0) return(tibble())
    if (!("Observación" %in% names(df))) df$`Observación` <- ""
    df$`Observación` <- ifelse(is.na(df$`Observación`) | df$`Observación` == "NA", "", as.character(df$`Observación`))
    cols_flores_deseadas <- c(
      "Fecha", "Evaluación Fecha", "Fecha Subida", "DNI", "Nombres", 
      "Modulo", "Turno", "Valvula", "VARIEDAD", "Punto",
      "Botones Florales", "Flores", "Yemas Hinchadas",
      "Muestra", "MFLORES", "TOTAL ORGANOS", "Observación"
    )
    cols_p <- intersect(cols_flores_deseadas, names(df))
    df %>% select(all_of(cols_p))
  })
  
  hist_ref_auditoria <- reactive({
    if (!is.null(rv_conteo_hist$bd_raw) && is.data.frame(rv_conteo_hist$bd_raw) && nrow(rv_conteo_hist$bd_raw) > 0) {
      return(rv_conteo_hist$bd_raw)
    }
    rv_conteo_hist$data
  })
  
  datos_flores_digitacion <- reactive({
    req(datos_flores_raw())
    identificar_errores_digitacion(datos_flores_raw(), "Flores", df_hist = hist_ref_auditoria())
  })
  
  # Helper: agrupa Error de Digitación por Válvula con resumen legible de variables y errores (estilo Mala Evaluación)
  agrupar_digitacion_por_valvula <- function(df, is_flores = TRUE) {
    if (is.null(df) || nrow(df) == 0) return(tibble())
    cols_est <- if (isTRUE(is_flores)) {
      c("Botones Florales", "Flores", "Yemas Hinchadas")
    } else {
      c("Bayas Pequeñas", "Bayas Grandes Verdes", "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras", "Bayas Cosechables")
    }
    sev_rank_fn <- function(s) {
      case_when(
        grepl("Alta", s, ignore.case = TRUE)   ~ 4L,
        grepl("Media", s, ignore.case = TRUE)  ~ 3L,
        grepl("Observ", s, ignore.case = TRUE) ~ 2L,
        TRUE                                   ~ 1L
      )
    }
    f_d <- extraer_solo_fecha(df$Fecha)
    df_p <- df %>%
      mutate(
        .fec_fmt  = ifelse(!is.na(f_d), format(f_d, "%d/%m/%Y"), as.character(Fecha)),
        .mod_c    = as.character(Modulo),
        .tur_n    = suppressWarnings(as.numeric(Turno)),
        .val_n    = suppressWarnings(as.numeric(Valvula)),
        .var_c    = if ("VARIEDAD" %in% names(.)) as.character(VARIEDAD) else "",
        .pto_i    = suppressWarnings(as.integer(Punto)),
        .dni_c    = if ("DNI" %in% names(.)) sub("\\.0+$", "", trimws(as.character(DNI))) else "",
        .nom_c    = if ("Nombres" %in% names(.)) trimws(as.character(Nombres)) else "",
        .sev_c    = if ("Severidad" %in% names(.)) as.character(Severidad) else "Media",
        .sev_r    = sev_rank_fn(.sev_c),
        .err_c    = if ("Tipo de Inconsistencia" %in% names(.)) as.character(`Tipo de Inconsistencia`) else "",
        .cat_c    = if ("Categoría" %in% names(.)) as.character(`Categoría`) else "Digitación"
      )
    
    extraer_vars_txt <- function(errs) {
      all_t <- paste(errs, collapse = " ; ")
      vs <- cols_est[vapply(cols_est, function(cn) grepl(cn, all_t, ignore.case = TRUE), logical(1))]
      if (grepl("TOTAL [ÓO]RGANOS", all_t, ignore.case = TRUE)) vs <- c(vs, "Total Órganos")
      if (grepl("plantas en 0", all_t, ignore.case = TRUE)) vs <- c(vs, "Plantas")
      if (grepl("DNI con longitud", all_t, ignore.case = TRUE)) vs <- c(vs, "DNI")
      if (grepl("Dato vac", all_t, ignore.case = TRUE)) vs <- c(vs, "Dato Vacío")
      vs <- unique(vs)
      if (length(vs) > 0) paste(vs, collapse = " · ") else "General"
    }
    
    resumir_errs_txt <- function(errs) {
      u <- unique(trimws(errs[nzchar(trimws(errs))]))
      if (length(u) == 0) return("Inconsistencia detectada")
      u_clean <- gsub("^Dispersión 2026:\\s*", "", u)
      paste(head(u_clean, 2), collapse = " ; ")
    }
    
    df_p %>%
      arrange(desc(.sev_r), .pto_i) %>%
      group_by(.fec_fmt, .mod_c, .tur_n, .val_n, .var_c) %>%
      summarise(
        Severidad = first(.sev_c),
        .max_sev  = max(.sev_r, na.rm = TRUE),
        .n_pts    = n(),
        Puntos    = {
          ps <- sort(unique(na.omit(.pto_i)))
          if (length(ps) > 0) sprintf("%d pt%s (%s)", length(ps), if (length(ps) == 1L) "" else "s", paste0("P", ps, collapse = ", ")) else paste0(n(), " reg.")
        },
        DNI       = {
          ds <- unique(.dni_c[nzchar(.dni_c)])
          if (length(ds) > 0) paste(ds, collapse = " / ") else "-"
        },
        Nombres   = {
          ns <- unique(.nom_c[nzchar(.nom_c)])
          if (length(ns) > 0) paste(ns, collapse = " / ") else "-"
        },
        `Variables con Error` = extraer_vars_txt(.err_c),
        `Resumen Error`       = resumir_errs_txt(.err_c),
        .groups = "drop"
      ) %>%
      arrange(desc(.max_sev), desc(.n_pts), .mod_c, .tur_n, .val_n) %>%
      transmute(
        Severidad,
        Fecha   = .fec_fmt,
        Modulo  = .mod_c,
        Turno   = .tur_n,
        Valvula = .val_n,
        VARIEDAD = .var_c,
        Puntos,
        DNI,
        Nombres,
        `Variables con Error`,
        `Resumen Error`
      )
  }
  
  datos_flores_digitacion_display <- reactive({
    agrupar_digitacion_por_valvula(datos_flores_digitacion(), is_flores = TRUE)
  })
  
  datos_flores_mala_eval <- reactive({
    req(datos_flores_raw())
    identificar_mala_evaluacion(
      datos_flores_raw(),
      tipo_eval = "Flores",
      df_hist = hist_ref_auditoria(),
      umbral_pct = rv_audit$umbral_mala_eval
    )
  })
  
  datos_flores_mala_eval_display <- reactive({
    datos_flores_mala_eval()
  })
  
  datos_flores_duplicados <- reactive({
    req(datos_flores_raw())
    identificar_duplicados_evaluacion(datos_flores_raw(), "Flores", rv_prog$data)
  })
  
  datos_flores_duplicados_display <- reactive({
    df <- datos_flores_duplicados()
    if (nrow(df) == 0) return(tibble())
    cols_pref <- c("Dictamen Duplicidad", "Acción Requerida", "Severidad", "Repeticiones", "Fecha", "DNI", "Nombres", "Modulo", "Turno", "Valvula", "VARIEDAD", "Punto", "Botones Florales", "Flores", "TOTAL ORGANOS")
    cols_p <- intersect(cols_pref, names(df))
    df %>% select(all_of(cols_p))
  })
  
  datos_flores_noprog <- reactive({
    req(datos_flores_raw(), rv_prog$data)
    identificar_no_programados_y_muestra(datos_flores_raw(), "Flores", rv_prog$data)
  })
  
  datos_flores_noprog_display <- reactive({
    df <- datos_flores_noprog()
    if (nrow(df) == 0) return(tibble())
    cols_pref <- c("Tipo de Incidencia", "Severidad", "Programado a", "DNI Programado", "Líder Módulo", "Fecha", "DNI", "Nombres", "Modulo", "Turno", "Valvula", "Punto")
    cols_p <- intersect(cols_pref, names(df))
    df %>% select(all_of(cols_p))
  })
  
  # FASES
  datos_fases_raw <- reactive({
    req(datos_eval_filtrado())
    df <- datos_eval_filtrado()
    col_lab <- names(df)[grepl("^tipo.*eval|^evalua", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
    if (is.na(col_lab)) return(tibble())
    df[grepl("fases", df[[col_lab]], ignore.case = TRUE), , drop = FALSE]
  })
  
  datos_fases_bd <- reactive({
    df <- datos_fases_raw()
    if (nrow(df) == 0) return(tibble())
    if (!("Observación" %in% names(df))) df$`Observación` <- ""
    df$`Observación` <- ifelse(is.na(df$`Observación`) | df$`Observación` == "NA", "", as.character(df$`Observación`))
    cols_fases_deseadas <- c(
      "Fecha", "Evaluación Fecha", "Fecha Subida", "DNI", "Nombres", 
      "Modulo", "Turno", "Valvula", "VARIEDAD", "Punto",
      "Bayas Pequeñas", "Bayas Grandes Verdes",
      "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras", "Bayas Cosechables",
      "Plantas Productivas", "Plantas No Productivas", "Total plantas",
      "Muestra", "MFASES", "TOTAL ORGANOS", "Observación"
    )
    cols_p <- intersect(cols_fases_deseadas, names(df))
    df %>% select(all_of(cols_p))
  })
  
  datos_fases_digitacion <- reactive({
    req(datos_fases_raw())
    identificar_errores_digitacion(datos_fases_raw(), "Fases", df_hist = hist_ref_auditoria())
  })
  
  datos_fases_digitacion_display <- reactive({
    agrupar_digitacion_por_valvula(datos_fases_digitacion(), is_flores = FALSE)
  })
  
  datos_fases_mala_eval <- reactive({
    req(datos_fases_raw())
    identificar_mala_evaluacion(
      datos_fases_raw(),
      tipo_eval = "Fases",
      df_hist = hist_ref_auditoria(),
      umbral_pct = rv_audit$umbral_mala_eval
    )
  })
  
  datos_fases_mala_eval_display <- reactive({
    datos_fases_mala_eval()
  })
  
  datos_fases_duplicados <- reactive({
    req(datos_fases_raw())
    identificar_duplicados_evaluacion(datos_fases_raw(), "Fases", rv_prog$data)
  })
  
  datos_fases_duplicados_display <- reactive({
    df <- datos_fases_duplicados()
    if (nrow(df) == 0) return(tibble())
    cols_pref <- c("Dictamen Duplicidad", "Acción Requerida", "Severidad", "Repeticiones", "Fecha", "DNI", "Nombres", "Modulo", "Turno", "Valvula", "VARIEDAD", "Punto", "Fase 1", "Fase 2", "TOTAL ORGANOS")
    cols_p <- intersect(cols_pref, names(df))
    df %>% select(all_of(cols_p))
  })
  
  datos_fases_noprog <- reactive({
    req(datos_fases_raw(), rv_prog$data)
    identificar_no_programados_y_muestra(datos_fases_raw(), "Fases", rv_prog$data)
  })
  
  datos_fases_noprog_display <- reactive({
    df <- datos_fases_noprog()
    if (nrow(df) == 0) return(tibble())
    cols_pref <- c("Tipo de Incidencia", "Severidad", "Programado a", "DNI Programado", "Líder Módulo", "Fecha", "DNI", "Nombres", "Modulo", "Turno", "Valvula", "Punto")
    cols_p <- intersect(cols_pref, names(df))
    df %>% select(all_of(cols_p))
  })
  
  # Helper común para agrupar Resumen de Errores hasta nivel VÁLVULA (Fase 1 y Fase 2)
  agrupar_resumen_errores_valvula <- function(df, incluir_labor = FALSE, separar_labor = FALSE) {
    if (is.null(df) || nrow(df) == 0) {
      return(list(display = tibble(), grupos = list()))
    }
    f_d <- extraer_solo_fecha(df$Fecha)
    df_prep <- df %>%
      mutate(
        .fec_lbl = ifelse(!is.na(f_d), format(f_d, "%d/%m/%Y"), as.character(Fecha)),
        .est_lbl = ifelse(
          grepl("elimin", as.character(Observacion_Datos), ignore.case = TRUE) |
            grepl("elimin", as.character(Valores_Corregidos), ignore.case = TRUE),
          "Eliminado",
          ifelse(grepl("correg", as.character(Estado_Error), ignore.case = TRUE), "Corregido", "Detectado")
        ),
        .dni_clean = ifelse(grepl("^LIDER:", as.character(DNI), ignore.case = TRUE), "Líder", as.character(DNI)),
        .grp_key   = paste(
          as.character(Categoria_Error),
          .fec_lbl,
          as.character(DNI),
          as.character(Modulo),
          as.character(Turno),
          as.character(Valvula),
          as.character(VARIEDAD),
          if (isTRUE(separar_labor)) as.character(Labor) else "",
          sep = "||"
        )
      )
    
    keys_ord <- unique(df_prep$.grp_key)
    grupos_list <- vector("list", length(keys_ord))
    rows_disp   <- vector("list", length(keys_ord))
    
    for (i in seq_along(keys_ord)) {
      g <- df_prep[df_prep$.grp_key == keys_ord[i], , drop = FALSE]
      grupos_list[[i]] <- g %>% select(-starts_with("."))
      
      ests <- unique(g$.est_lbl)
      est_g <- if (all(ests == "Corregido")) {
        "Corregido"
      } else if (all(ests == "Eliminado")) {
        "Eliminado"
      } else if (any(ests %in% c("Corregido", "Eliminado"))) {
        "Parcial"
      } else {
        "Detectado"
      }
      
      ptos_u <- sort(unique(na.omit(suppressWarnings(as.integer(g$Punto)))))
      ptos_txt <- if (length(ptos_u) > 0) {
        sprintf("%d reg. (%s)", nrow(g), paste0("P", ptos_u, collapse = ", "))
      } else {
        sprintf("%d reg.", nrow(g))
      }
      
      labs_u <- unique(trimws(as.character(g$Labor)))
      labs_u <- labs_u[nzchar(labs_u)]
      labs_short <- gsub("Conteo de ", "", labs_u, ignore.case = TRUE)
      lab_txt <- if (length(labs_short) > 0) paste(labs_short, collapse = ", ") else "-"
      
      obs_u <- unique(trimws(as.character(g$Observacion_Datos)))
      obs_u <- obs_u[!is.na(obs_u) & nzchar(obs_u) & obs_u != "-"]
      cambio_txt <- if (est_g == "Eliminado") {
        "Registro eliminado"
      } else if (est_g %in% c("Corregido", "Parcial")) {
        if (length(obs_u) > 0) obs_u[1] else "Corregido"
      } else {
        "Sin corrección aún"
      }
      
      det_u <- unique(trimws(as.character(g$Detalle_Error_Original)))
      det_u <- det_u[!is.na(det_u) & nzchar(det_u)]
      det_txt <- if (length(det_u) > 0) det_u[1] else as.character(g$Categoria_Error[1])
      
      ubic_txt <- paste0(
        "M", trimws(as.character(g$Modulo[1])),
        "-T", sub("\\.0+$", "", trimws(as.character(g$Turno[1]))),
        "-V", sub("\\.0+$", "", trimws(as.character(g$Valvula[1])))
      )
      row_i <- tibble(
        Estado            = est_g,
        `Categoría`       = as.character(g$Categoria_Error[1]),
        Fecha             = g$.fec_lbl[1],
        DNI               = g$.dni_clean[1],
        Evaluador         = as.character(g$Nombres[1]),
        `Ubicación`       = ubic_txt,
        Variedad          = as.character(g$VARIEDAD[1]),
        Puntos            = ptos_txt,
        `Cambio / Estado` = cambio_txt,
        `Error Detectado` = det_txt
      )
      if (isTRUE(incluir_labor)) {
        row_i <- row_i %>% mutate(Labores = lab_txt, .after = `Categoría`)
      }
      rows_disp[[i]] <- row_i
    }
    
    list(display = bind_rows(rows_disp), grupos = grupos_list)
  }
  
  # Resumen de Errores y Correcciones de Fase 2 (Digitación, Mala Evaluación o Duplicidad) · Conteo (Flores) + Fases
  datos_resumen_errores_f2_base <- reactive({
    df_reg <- rv_errores_originales()
    if (is.null(df_reg) || !is.data.frame(df_reg) || nrow(df_reg) == 0) return(crear_registro_errores_vacio())
    
    df <- df_reg[grepl("flores|fases", as.character(df_reg$Labor), ignore.case = TRUE), , drop = FALSE]
    if (nrow(df) == 0) return(crear_registro_errores_vacio())
    
    # Solo categorías propias de Fase 2: Digitación, Mala Evaluación o Duplicidad
    es_f2_cat <- grepl("digitaci|dispersi|at[ií]pic|vac[ií]o|mala evaluaci|duplic", as.character(df$Categoria_Error), ignore.case = TRUE)
    df <- df[es_f2_cat, , drop = FALSE]
    if (nrow(df) == 0) return(crear_registro_errores_vacio())
    
    sem_sel <- input$filtro_master_semana
    if (!is.null(sem_sel) && nzchar(sem_sel) && sem_sel != "todas") {
      df <- df[which(suppressWarnings(as.integer(df$Semana_Num)) == as.integer(sem_sel)), , drop = FALSE]
    }
    if (nrow(df) == 0) return(crear_registro_errores_vacio())
    
    if (identical(rv_audit$alcance, "archivo")) {
      f_arch <- fechas_archivo_subido()
      if (length(f_arch) > 0) {
        f_reg <- extraer_solo_fecha(df$Fecha)
        df <- df[which(!is.na(f_reg) & (f_reg %in% as.Date(f_arch))), , drop = FALSE]
      }
    }
    if (nrow(df) == 0) return(crear_registro_errores_vacio())
    
    df %>% arrange(desc(Estado_Error == "Corregido en auditoría"), desc(Fecha_Hora_Registro))
  })
  
  # Vista agrupada por válvula de TODAS las labores (alimenta KPIs, contadores y el PNG)
  datos_resumen_errores_f2_all_disp <- reactive({
    agrupar_resumen_errores_valvula(datos_resumen_errores_f2_base(), incluir_labor = TRUE, separar_labor = TRUE)$display
  })
  
  # Tabla activa: respeta el filtro Todos / Conteo / Fases de la pestaña
  datos_resumen_errores_f2_raw <- reactive({
    df <- datos_resumen_errores_f2_base()
    sel <- if (is.null(rv_audit$res_labor)) "todos" else rv_audit$res_labor
    if (identical(sel, "flores")) {
      df <- df[grepl("flores", as.character(df$Labor), ignore.case = TRUE), , drop = FALSE]
    } else if (identical(sel, "fases")) {
      df <- df[grepl("fases", as.character(df$Labor), ignore.case = TRUE), , drop = FALSE]
    }
    if (nrow(df) == 0) return(crear_registro_errores_vacio())
    df
  })
  
  datos_resumen_errores_f2_agrup <- reactive({
    agrupar_resumen_errores_valvula(datos_resumen_errores_f2_raw(), incluir_labor = TRUE, separar_labor = TRUE)
  })
  
  datos_resumen_errores_f2_display <- reactive({
    datos_resumen_errores_f2_agrup()$display
  })
  
  # Resumen de Errores y Correcciones de Fase 1 (solo errores de Fase 1: Ubicación, Variedad, Sin Prog., Fuera de Fecha, Sobrante, Mala Prog., etc.)
  datos_resumen_errores_f1_raw <- reactive({
    df_reg <- rv_errores_originales()
    if (is.null(df_reg) || !is.data.frame(df_reg) || nrow(df_reg) == 0) return(crear_registro_errores_vacio())
    
    es_f2_cat <- grepl("digitaci|dispersi|at[ií]pic|vac[ií]o|mala evaluaci|duplic", as.character(df_reg$Categoria_Error), ignore.case = TRUE)
    # Excluir duplicado heredado "No Programado / Muestra" (ya registrado bajo "Mala Programación (Líder)")
    es_dup_np <- trimws(as.character(df_reg$Categoria_Error)) == "No Programado / Muestra"
    df <- df_reg[!es_f2_cat & !es_dup_np, , drop = FALSE]
    if (nrow(df) == 0) return(crear_registro_errores_vacio())
    
    sem_sel <- input$filtro_master_semana
    if (!is.null(sem_sel) && nzchar(sem_sel) && sem_sel != "todas") {
      df <- df[which(suppressWarnings(as.integer(df$Semana_Num)) == as.integer(sem_sel)), , drop = FALSE]
    }
    if (nrow(df) == 0) return(crear_registro_errores_vacio())
    
    if (es_alcance_archivo_activo()) {
      f_arch <- fechas_archivo_subido()
      if (length(f_arch) > 0) {
        f_reg <- extraer_solo_fecha(df$Fecha)
        df <- df[which(!is.na(f_reg) & (f_reg %in% as.Date(f_arch))), , drop = FALSE]
      }
    }
    if (nrow(df) == 0) return(crear_registro_errores_vacio())
    
    df %>% arrange(desc(Estado_Error == "Corregido en auditoría"), desc(Fecha_Hora_Registro))
  })
  
  datos_resumen_errores_f1_agrup <- reactive({
    agrupar_resumen_errores_valvula(datos_resumen_errores_f1_raw(), incluir_labor = TRUE)
  })
  
  datos_resumen_errores_f1_display <- reactive({
    datos_resumen_errores_f1_agrup()$display
  })
  
  # EVALUADORES: RESUMEN (ALIMENTADO DEL REGISTRO DE ERRORES ORIGINALES) Y RANKING
  datos_evals_resumen <- reactive({
    req(datos_eval_filtrado())
    generar_resumen_evaluadores_integral(
      df_bd = datos_eval_filtrado(),
      prog_data = rv_prog$data,
      df_dig = bind_rows(datos_flores_digitacion(), datos_fases_digitacion()),
      df_mala_eval = bind_rows(datos_flores_mala_eval(), datos_fases_mala_eval()),
      df_dup = bind_rows(datos_flores_duplicados(), datos_fases_duplicados()),
      df_noprog = bind_rows(datos_flores_noprog(), datos_fases_noprog()),
      df_ff = if (!is.null(datos_fuera_fecha_audit())) datos_fuera_fecha_audit() else NULL,
      df_reg_errores = datos_registro_errores_audit()
    )
  })
  
  datos_evals_ranking <- reactive({
    req(datos_eval_filtrado())
    generar_ranking_evaluadores(datos_eval_filtrado())
  })
  
  # ----------------------------------------------------------------------------
  # FRANJA SUPERIOR DE KPIS DINÁMICA POR PESTAÑA (TIPOGRAFÍA PURA, CERO ICONOS)
  # ----------------------------------------------------------------------------
  output$ui_kpi_strip <- renderUI({
    kpi_item <- function(label, value, tone = NULL, sub = NULL) {
      val_cls <- paste("kpi-value", if (!is.null(tone) && nzchar(tone)) paste0("is-", tone) else "")
      dot_el  <- if (!is.null(tone) && nzchar(tone)) tags$span(class = paste0("kpi-tone-dot is-", tone)) else NULL
      tags$div(
        class = "kpi-card",
        tags$div(
          class = "kpi-meta",
          tags$span(class = "kpi-label", dot_el, label),
          tags$span(class = val_cls, value),
          if (!is.null(sub) && nzchar(sub)) tags$span(class = "kpi-sub", sub)
        )
      )
    }
    
    if (identical(rv$vista_activa, "auditoria_detallada")) {
      labor_activa <- rv_audit$labor
      
      if (labor_activa == "evaluadores") {
        df_res <- datos_evals_resumen()
        df_rnk <- datos_evals_ranking()
        n_evals_tot <- nrow(df_res)
        top1_nom <- if (nrow(df_rnk) > 0) df_rnk$Evaluador[1] else "—"
        top1_org <- if (nrow(df_rnk) > 0) paste0(format(df_rnk$`Total Órganos Contados`[1], big.mark = ","), " órg.") else "0"
        n_con_err <- sum(df_res$`Total Incidencias` > 0)
        tot_incidencias <- sum(df_res$`Total Incidencias`)
        
        return(
          tags$div(
            class = "kpi-strip",
            kpi_item("Evaluadores activos", n_evals_tot),
            kpi_item("Mayor conteo (#1)", top1_org, tone = "success", sub = top1_nom),
            kpi_item("Con incidencias", n_con_err, tone = if (n_con_err > 0) "warn" else NULL),
            kpi_item("Total incidencias", format(tot_incidencias, big.mark = ","), tone = if (tot_incidencias > 0) "danger" else NULL)
          )
        )
      }
      
      is_flores <- (labor_activa == "flores")
      df_raw  <- if (is_flores) datos_flores_raw() else datos_fases_raw()
      df_dig  <- if (is_flores) datos_flores_digitacion() else datos_fases_digitacion()
      df_mala <- if (is_flores) datos_flores_mala_eval() else datos_fases_mala_eval()
      df_dup  <- if (is_flores) datos_flores_duplicados() else datos_fases_duplicados()
      df_nop  <- if (is_flores) datos_flores_noprog() else datos_fases_noprog()
      
      n_tot  <- nrow(df_raw)
      n_dig  <- nrow(df_dig)
      n_mala <- nrow(df_mala)
      n_dup  <- nrow(df_dup)
      n_nop  <- nrow(df_nop)
      n_val  <- max(0, n_tot - n_dup - n_nop)
      
      sub_alc_f2 <- if (es_audit_archivo_activo()) "Solo archivo subido" else "Toda la semana"
      return(
        tags$div(
          class = "kpi-strip",
          kpi_item(paste("Total", if (is_flores) "Flores" else "Fases"), format(n_tot, big.mark = ","), sub = sub_alc_f2),
          kpi_item("Registros válidos", format(n_val, big.mark = ","), tone = "success"),
          kpi_item("Dispersión / Digitación", format(n_dig, big.mark = ","), tone = if (n_dig > 0) "danger" else NULL),
          kpi_item("Mala evaluación (válvulas)", format(n_mala, big.mark = ","), tone = if (n_mala > 0) "warn" else NULL),
          kpi_item("Duplicidades", format(n_dup, big.mark = ","), tone = if (n_dup > 0) "purple" else NULL)
        )
      )
    }
    
    tab <- rv$active_tab
    
    if (tab == "programacion") {
      req(rv_prog$data)
      df_p <- programacion_filtrada()
      sem_txt <- if (!is.null(input$filtro_master_semana) && input$filtro_master_semana == "todas") {
        "Todas"
      } else {
        paste("Semana", isolate(input$filtro_master_semana))
      }
      tags$div(
        class = "kpi-strip",
        kpi_item("Programaciones", format(nrow(df_p), big.mark = ",")),
        kpi_item("Trabajadores únicos", length(unique(df_p$Trabajador))),
        kpi_item("Periodo", sem_txt),
        kpi_item("Módulos cubiertos", length(unique(df_p$Modulo)))
      )
    } else if (tab == "fuera_fecha") {
      req(conteo_consolidado_activo())
      df_ff <- datos_fuera_fecha()
      n_ff <- nrow(df_ff)
      n_evals_ff <- if (n_ff > 0 && "DNI Responsable" %in% names(df_ff)) length(unique(df_ff$`DNI Responsable`)) else 0
      tags$div(
        class = "kpi-strip",
        kpi_item("Fuera de fecha", format(n_ff, big.mark = ","), tone = if (n_ff > 0) "warn" else "success"),
        kpi_item("Evaluadores incumplidos", n_evals_ff),
        kpi_item("Regla de cierre", "17:30 / 18:30", sub = "Con equipo · Sin equipo"),
        kpi_item("Registros a tiempo", format(max(0, nrow(datos_filtrados()) - n_ff), big.mark = ","), tone = "success")
      )
    } else if (tab == "validacion") {
      # En Validación los contadores viven en la barra de sub-pestañas para evitar duplicidad y ganar altura útil
      return(NULL)
    } else if (tab == "errores") {
      req(conteo_consolidado_activo(), rv_prog$data)
      df_err <- datos_errores_evaluador()
      n_evals_err <- nrow(df_err)
      tot_err <- sum(df_err$`Total Errores`)
      criticos <- sum(df_err$`Nivel de Incidencia` == "Crítico")
      top_ev <- if (n_evals_err > 0) df_err$Responsable[1] else "Ninguno"
      
      tags$div(
        class = "kpi-strip",
        kpi_item("Evaluadores con errores", n_evals_err),
        kpi_item(paste0("Total errores (", obtener_texto_corte_auditoria_corto(semana_eval_activa()), ")"), format(tot_err, big.mark = ","), tone = if (tot_err > 0) "danger" else NULL),
        kpi_item("Casos críticos (≥ 12)", criticos, tone = if (criticos > 0) "warn" else NULL),
        kpi_item("Mayor incidencia", if (n_evals_err > 0) paste0(df_err$`Total Errores`[1], " err.") else "0", sub = top_ev)
      )
    } else if (tab == "mapa") {
      res <- datos_mapa_evaluaciones()
      k <- res$kpis
      tone_cump <- if (k$cumplimiento_pct >= 95) "success" else if (k$cumplimiento_pct >= 75) "warn" else "danger"
      tags$div(
        class = "kpi-strip",
        kpi_item(
          "Cumplimiento",
          sprintf("%.1f%%", k$cumplimiento_pct),
          tone = tone_cump,
          sub = sprintf("%s / %s válv. prog.", format(k$evaluadas, big.mark = ","), format(k$programadas, big.mark = ","))
        ),
        kpi_item(
          "Jornales totales",
          format(k$jornales_total, big.mark = ","),
          sub = sprintf("Conteo: %s · Fases: %s", format(k$jornales_flores, big.mark = ","), format(k$jornales_fases, big.mark = ","))
        ),
        kpi_item(
          "Plantas evaluadas",
          format(k$plantas_total, big.mark = ","),
          sub = sprintf("%.1f pl/válv · %.1f pl/jornal", k$plantas_por_valvula, k$plantas_por_jornal)
        ),
        kpi_item(
          "Jornales / día",
          sprintf("%.1f", k$jornales_por_dia),
          sub = sprintf("%d días · Frec. acum. %.1f%%", k$dias_activos, k$frec_acum_max_pct)
        ),
        kpi_item(
          "Faltantes / Fuera fecha",
          paste0(k$faltantes, " / ", k$fuera_fecha),
          tone = if ((k$faltantes + k$incompletas) > 0) "danger" else if (k$fuera_fecha > 0) "warn" else "success",
          sub = sprintf("%d incomp. · %d no prog.", k$incompletas, k$no_prog)
        )
      )
    } else {
      req(conteo_consolidado_activo())
      df <- datos_tabla_datos()
      df_ff <- datos_fuera_fecha()
      sub_d <- if (es_datos_archivo_activo()) "Solo archivo subido" else "Toda la información (RDS + archivo)"
      tags$div(
        class = "kpi-strip",
        kpi_item("Registros (Flores / Fases)", format(nrow(df), big.mark = ","), sub = sub_d),
        kpi_item("Fuera de fecha", format(nrow(df_ff), big.mark = ","), tone = if (nrow(df_ff) > 0) "warn" else "success"),
        kpi_item("Módulos activos", length(unique(df$Modulo))),
        kpi_item("Variedades", if ("Variedad" %in% names(df)) length(unique(na.omit(df$Variedad))) else "—")
      )
    }
  })
  
  # ----------------------------------------------------------------------------
  # CONTENIDO PRINCIPAL DINÁMICO (VISTAS Y TABLAS)
  # ----------------------------------------------------------------------------
  output$ui_main_content <- renderUI({
    if (isTRUE(rv$is_loading)) {
      return(
        tags$div(
          class = "ek-loader-wrapper",
          tags$div(
            class = "ek-loader-status-banner",
            tags$div(class = "ek-loader-step-info", tags$span(class = "ek-dot ek-dot-loading"), tags$span(rv$loading_step)),
            tags$div(class = "ek-stepper-track", tags$div(class = "ek-stepper-fill"))
          ),
          tags$div(class = "ek-skeleton-table",
                   tags$div(class = "ek-skeleton-header-row", lapply(1:7, function(i) tags$div(class = "ek-skeleton-header-cell ek-shimmer-base", style = paste0("width: ", c(85, 70, 95, 60, 80, 75, 90)[i], "%;")))),
                   lapply(1:8, function(r) tags$div(class = "ek-skeleton-body-row", lapply(1:7, function(c) tags$div(class = "ek-skeleton-cell ek-shimmer-base", style = paste0("width: ", 45 + ((r * 17 + c * 23) %% 50), "%;"))))))
        )
      )
    }
    
    # --------------------------------------------------------------------------
    # VISTA 2: AUDITORÍA DETALLADA (CONTEO / FASE / EVALUADORES)
    # --------------------------------------------------------------------------
    if (identical(rv$vista_activa, "auditoria_detallada")) {
      labor_activa <- rv_audit$labor
      subtab <- rv_audit$subtab
      
      n_flores <- nrow(datos_flores_raw())
      n_fases  <- nrow(datos_fases_raw())
      n_evals  <- nrow(datos_evals_resumen())
      
      is_evaluadores <- (labor_activa == "evaluadores")
      is_resumen <- (labor_activa == "resumen_errores")
      is_flores <- (labor_activa == "flores")
      
      # Resumen de errores (todas las labores): base para badge, KPIs y filtros
      df_res_all <- datos_resumen_errores_f2_all_disp()
      n_res_tab  <- nrow(df_res_all)
      n_cur_res_e <- 0L
      
      # Datasets según labor
      if (!is_evaluadores && !is_resumen) {
        df_sub_datos <- if (is_flores) datos_flores_bd() else datos_fases_bd()
        df_sub_dig   <- if (is_flores) datos_flores_digitacion_display() else datos_fases_digitacion_display()
        df_sub_mala  <- if (is_flores) datos_flores_mala_eval_display() else datos_fases_mala_eval_display()
        df_sub_dup   <- if (is_flores) datos_flores_duplicados_display() else datos_fases_duplicados_display()
        
        n_cur_datos <- nrow(df_sub_datos)
        n_cur_dig   <- nrow(df_sub_dig)
        n_cur_mala  <- nrow(df_sub_mala)
        n_cur_dup   <- nrow(df_sub_dup)
      } else if (is_resumen) {
        df_res_tabla <- datos_resumen_errores_f2_display()
        n_cur_res_e  <- nrow(df_res_tabla)
      } else {
        df_resumen <- datos_evals_resumen()
        df_ranking <- datos_evals_ranking()
        df_reg_ori <- datos_registro_errores_audit()
        n_cur_res <- nrow(df_resumen)
        n_cur_rnk <- nrow(df_ranking)
        n_cur_reg <- nrow(df_reg_ori)
      }
      
      return(
        tags$div(
          class = "audit-view-container ek-fade-in",
          
          # Header minimalista de Fase 2
          tags$div(
            class = "audit-view-header",
            tags$div(
              class = "audit-view-header-left",
              tags$div(
                class = "audit-view-badge-row",
                actionButton(
                  "btn_volver_general",
                  label = tagList(
                    HTML('<svg width="13" height="13" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12.5 8h-9M7.5 3.5L3 8l4.5 4.5"/></svg>'),
                    tags$span("Vista General")
                  ),
                  class = "btn-volver-general"
                ),
                tags$span(class = "brand-sep", "/"),
                tags$h2(class = "audit-view-title", "Auditoría Detallada"),
                tags$span(
                  class = paste0("audit-view-tag", if (ES_ENTORNO_PROD) " is-prod-tag" else ""),
                  sprintf("%s · %s", ETIQUETA_ENTORNO_CONTEO, NOMBRE_RDS_ACTIVO)
                )
              ),
              tags$p(class = "audit-view-subtitle", 
                     sprintf("Espejo RDS activo. Al concluir la revisión, confirma el volcado definitivo en %s.", NOMBRE_EXCEL_ACTIVO))
            ),
            tags$div(
              class = "audit-view-header-actions",
              if (!isTRUE(rv_consolidacion$excel_guardado) && coalesce(rv_consolidacion$cambios_sin_volcar, 0L) > 0L) {
                n_cv <- as.integer(rv_consolidacion$cambios_sin_volcar)
                tags$span(
                  class = "ek-pending-excel-pill",
                  tags$span(class = "ek-pending-excel-dot"),
                  tags$span(sprintf("%d cambio%s sin volcar", n_cv, if (n_cv == 1L) "" else "s"))
                )
              },
              actionButton(
                "btn_abrir_modal_volcar_excel",
                label = tagList(
                  tags$span(
                    if (isTRUE(rv_consolidacion$excel_guardado)) {
                      sprintf("Guardado en Excel (%s)", ETIQUETA_ENTORNO_CONTEO)
                    } else {
                      sprintf("Guardar en Excel (%s)", ETIQUETA_ENTORNO_CONTEO)
                    }
                  ),
                  if (!isTRUE(rv_consolidacion$excel_guardado) && coalesce(rv_consolidacion$n_pendientes_nuevas, 0L) > 0L) {
                    tags$span(class = "btn-excel-badge", paste0("+", format(rv_consolidacion$n_pendientes_nuevas, big.mark = ",")))
                  }
                ),
                class = paste0("btn-guardar-excel-final", if (isTRUE(rv_consolidacion$excel_guardado)) " is-saved" else "")
              )
            )
          ),
          
          # Segmented Control Principal: Conteo (Flores) · Fase (Fases) · Evaluadores & Ranking + Conmutador Archivo / Todos
          {
            has_lote_f2 <- has_archivo_f2()
            es_arch_f2  <- es_audit_archivo_activo()
            n_lote_f2   <- if (has_lote_f2) nrow(datos_eval_lote_filtrado()) else 0L
            n_todos_f2  <- nrow(datos_eval_todos_filtrado())
            fechas_l_f2 <- fechas_audit_archivo()
            lbl_f_f2    <- if (length(fechas_l_f2) == 1) format(fechas_l_f2[1], "%d/%m") else if (length(fechas_l_f2) > 1) paste0(format(min(fechas_l_f2), "%d/%m"), "–", format(max(fechas_l_f2), "%d/%m")) else ""
            
            tags$div(
              style = "display: flex; align-items: center; justify-content: space-between; flex-wrap: wrap; gap: 10px;",
              tags$div(
                class = "labor-main-tabs-wrap",
                actionButton(
                  "btn_audit_labor_flores",
                  label = tagList(
                    tags$span("Conteo (Flores)"),
                    tags$span(class = "labor-tab-badge", format(n_flores, big.mark = ","))
                  ),
                  class = paste0("btn-labor-main-tab", if (labor_activa == "flores") " is-active-flores" else "")
                ),
                actionButton(
                  "btn_audit_labor_fases",
                  label = tagList(
                    tags$span("Fase (Fases)"),
                    tags$span(class = "labor-tab-badge", format(n_fases, big.mark = ","))
                  ),
                  class = paste0("btn-labor-main-tab", if (labor_activa == "fases") " is-active-fases" else "")
                ),
                actionButton(
                  "btn_audit_labor_evaluadores",
                  label = tagList(
                    tags$span("Evaluadores & Ranking"),
                    tags$span(class = "labor-tab-badge", format(n_evals, big.mark = ","))
                  ),
                  class = paste0("btn-labor-main-tab", if (labor_activa == "evaluadores") " is-active-evals" else "")
                ),
                actionButton(
                  "btn_audit_labor_resumen_errores",
                  label = tagList(
                    tags$span("Resumen de Errores"),
                    tags$span(class = paste0("labor-tab-badge", if (n_res_tab == 0) " is-zero" else ""), format(n_res_tab, big.mark = ","))
                  ),
                  class = paste0("btn-labor-main-tab", if (labor_activa == "resumen_errores") " is-active-resumen" else "")
                )
              ),
              if (has_lote_f2) {
                es_subido_f2 <- (!is.null(rv$bd_lote_activo) && is.data.frame(rv$bd_lote_activo) && nrow(rv$bd_lote_activo) > 0) ||
                                (!is.null(rv$fechas_ultimo_archivo) && length(rv$fechas_ultimo_archivo) > 0)
                pref_f2_lbl  <- if (es_subido_f2) "Día subido" else "Hoy"
                tags$div(
                  class = "ek-map-segmented",
                  actionButton(
                    "btn_audit_alcance_archivo",
                    label = tagList(
                      tags$span(if (nzchar(lbl_f_f2)) paste0(pref_f2_lbl, " (", lbl_f_f2, ")") else pref_f2_lbl),
                      tags$span(class = "audit-subtab-badge", style = "margin-left: 4px;", format(n_lote_f2, big.mark = ","))
                    ),
                    class = paste0("ek-map-seg-btn", if (es_arch_f2) " is-active" else "")
                  ),
                  actionButton(
                    "btn_audit_alcance_todos",
                    label = tagList(
                      tags$span("Semana completa"),
                      tags$span(class = "audit-subtab-badge", style = "margin-left: 4px;", format(n_todos_f2, big.mark = ","))
                    ),
                    class = paste0("ek-map-seg-btn", if (!es_arch_f2) " is-active" else "")
                  )
                )
              }
            )
          },
          
          # Card Contenedor de Subtabs y Tabla
          tags$div(
            class = "audit-subtabs-card",
            
            # Subtabs Bar
            tags$div(
              class = "audit-subtabs-bar",
              if (!is_evaluadores && !is_resumen) {
                tags$div(
                  class = "audit-subtabs-group",
                  actionButton(
                    "btn_audit_subtab_datos",
                    label = tagList(
                      tags$span("Datos (BD)"),
                      tags$span(class = "audit-subtab-badge", format(n_cur_datos, big.mark = ","))
                    ),
                    class = paste0("btn-audit-subtab", if (subtab == "datos") " is-active" else "")
                  ),
                  actionButton(
                    "btn_audit_subtab_digitacion",
                    label = tagList(
                      tags$span("Error de Digitación"),
                      tags$span(class = "audit-subtab-badge", format(n_cur_dig, big.mark = ","))
                    ),
                    class = paste0("btn-audit-subtab is-error-tab", if (n_cur_dig == 0) " is-zero" else "", if (subtab == "digitacion") " is-active" else "")
                  ),
                  actionButton(
                    "btn_audit_subtab_mala_eval",
                    label = tagList(
                      tags$span("Mala Evaluación"),
                      tags$span(class = "audit-subtab-badge", format(n_cur_mala, big.mark = ","))
                    ),
                    class = paste0("btn-audit-subtab is-mala-eval-tab", if (n_cur_mala == 0) " is-zero" else "", if (subtab == "mala_eval") " is-active" else "")
                  ),
                  actionButton(
                    "btn_audit_subtab_duplicidad",
                    label = tagList(
                      tags$span("Duplicidad"),
                      tags$span(class = "audit-subtab-badge", format(n_cur_dup, big.mark = ","))
                    ),
                    class = paste0("btn-audit-subtab is-dup-tab", if (n_cur_dup == 0) " is-zero" else "", if (subtab == "duplicidad") " is-active" else "")
                  )
                )
              } else if (is_resumen) {
                n_all_fl <- sum(grepl("flores", as.character(df_res_all$Labores), ignore.case = TRUE))
                n_all_fa <- sum(grepl("fases", as.character(df_res_all$Labores), ignore.case = TRUE))
                sel_rl   <- if (is.null(rv_audit$res_labor)) "todos" else rv_audit$res_labor
                pill_rl <- function(val, lbl, n) {
                  tags$button(
                    type = "button",
                    class = paste0("ek-res-pill", if (identical(sel_rl, val)) " is-active" else ""),
                    onclick = sprintf("Shiny.setInputValue('res_err_labor_sel', '%s', {priority:'event'});", val),
                    tags$span(lbl),
                    tags$span(class = "ek-res-pill-n", format(n, big.mark = ","))
                  )
                }
                tags$div(
                  class = "audit-subtabs-group ek-res-pills",
                  pill_rl("todos",  "Todos",            n_res_tab),
                  pill_rl("flores", "Conteo (Flores)",  n_all_fl),
                  pill_rl("fases",  "Fases",            n_all_fa)
                )
              } else {
                tags$div(
                  class = "audit-subtabs-group",
                  actionButton(
                    "btn_evals_subtab_resumen",
                    label = tagList(
                      tags$span("Consolidado de Errores"),
                      tags$span(class = "audit-subtab-badge", format(n_cur_res, big.mark = ","))
                    ),
                    class = paste0("btn-audit-subtab is-error-tab", if (subtab == "resumen_evals") " is-active" else "")
                  ),
                  actionButton(
                    "btn_evals_subtab_registro",
                    label = tagList(
                      tags$span("Registro de Errores Originales"),
                      tags$span(class = "audit-subtab-badge", format(n_cur_reg, big.mark = ","))
                    ),
                    class = paste0("btn-audit-subtab is-mala-eval-tab", if (subtab == "registro_originales") " is-active" else "")
                  ),
                  actionButton(
                    "btn_evals_subtab_ranking",
                    label = tagList(
                      tags$span("Ranking de Productividad"),
                      tags$span(class = "audit-subtab-badge", format(n_cur_rnk, big.mark = ","))
                    ),
                    class = paste0("btn-audit-subtab is-ranking-tab", if (subtab == "ranking") " is-active" else "")
                  )
                )
              },
              tags$div(
                class = "audit-subtabs-context",
                style = "display: flex; align-items: center; gap: 10px;",
                tags$span(
                  if (is_resumen) {
                    "Válvulas con error de Conteo y Fases · clic en una fila para ver el detalle antes/después"
                  } else if (!is_evaluadores) {
                    if (subtab == "datos") "Base de datos editable · refleja cambios y observaciones"
                    else if (subtab == "digitacion") "Dispersión 2026 por estadio · clic para ver gráfico y editar"
                    else if (subtab == "mala_eval") "Empírico 2026 vs pares de variedad · clic para gráfico y edición"
                    else if (subtab == "duplicidad") "Matriz de 4 reglas · clic para editar o eliminar"
                    else ""
                  } else {
                    if (subtab == "ranking") "Mayor conteo acumulado de órganos"
                    else if (subtab == "registro_originales") "Historial inmutable de errores originales y correcciones"
                    else "Incidencias por evaluador alimentadas del registro de errores"
                  }
                ),
                if (!is_evaluadores && !is_resumen && subtab %in% c("digitacion", "mala_eval")) {
                  actionButton(
                    "btn_ver_umbrales_2026",
                    label = "Umbrales 2026",
                    class = "ek-bar-btn is-ghost",
                    style = "height: 28px; padding: 0 10px; font-size: 11.5px; white-space: nowrap;",
                    title = "Ver percentiles empíricos (P50 / P85 / P90 / P95) calculados sobre la Campaña 2026"
                  )
                },
                if (is_resumen) {
                  actionButton(
                    "btn_exportar_errores_img_f2",
                    label = tagList(
                      HTML('<svg width="13" height="13" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" style="margin-right:5px;" aria-hidden="true"><rect x="2" y="2.5" width="12" height="11" rx="1.5"/><circle cx="6" cy="6.5" r="1.1"/><path d="M14 11l-3.2-3.2L5 13.5"/></svg>'),
                      tags$span("Exportar imagen")
                    ),
                    class = "ek-bar-btn ek-bar-btn-export",
                    style = "height: 30px; padding: 0 12px; font-size: 12px; white-space: nowrap;",
                    title = "Exportar el resumen de errores de Conteo y Fases como imagen PNG"
                  )
                }
              )
            ),
            
            # Contenido de la Tabla
            tags$div(
              class = "audit-table-content",
              if (is_resumen) {
                kp_tot  <- n_res_tab
                kp_cor  <- sum(df_res_all$Estado %in% c("Corregido", "Eliminado"))
                kp_pen  <- sum(df_res_all$Estado %in% c("Detectado", "Parcial"))
                kp_fl   <- sum(grepl("flores", as.character(df_res_all$Labores), ignore.case = TRUE))
                kp_fa   <- sum(grepl("fases", as.character(df_res_all$Labores), ignore.case = TRUE))
                cat_dig <- sum(grepl("digitaci|dispersi|at[ií]pic|vac[ií]o", as.character(df_res_all$`Categoría`), ignore.case = TRUE))
                cat_mal <- sum(grepl("mala evaluaci", as.character(df_res_all$`Categoría`), ignore.case = TRUE))
                cat_dup <- sum(grepl("duplic", as.character(df_res_all$`Categoría`), ignore.case = TRUE))
                kpi_card <- function(lbl, val, tono = "neutral", sub = NULL) {
                  tags$div(
                    class = paste0("ek-res-kpi is-", tono, if (val == 0) " is-zero" else ""),
                    tags$span(class = "ek-res-kpi-lbl", lbl),
                    tags$span(class = "ek-res-kpi-val", format(val, big.mark = ",")),
                    if (!is.null(sub)) tags$span(class = "ek-res-kpi-sub", sub)
                  )
                }
                tagList(
                  tags$div(
                    class = "ek-res-kpis",
                    kpi_card("Válvulas con error", kp_tot, "neutral", "Conteo + Fases"),
                    kpi_card("Corregidas", kp_cor, "ok", "Cuentan al evaluador"),
                    kpi_card("Pendientes", kp_pen, "warn", "Sin corregir aún"),
                    kpi_card("Conteo (Flores)", kp_fl, "flores"),
                    kpi_card("Fases", kp_fa, "fases")
                  ),
                  tags$div(
                    class = "ek-res-cats",
                    tags$span(class = "ek-res-cats-lbl", "Por tipo"),
                    tags$span(class = "ek-res-cat-chip", tags$span(class = "ek-res-cat-dot is-dig"), "Digitación", tags$b(cat_dig)),
                    tags$span(class = "ek-res-cat-chip", tags$span(class = "ek-res-cat-dot is-mal"), "Mala Evaluación", tags$b(cat_mal)),
                    tags$span(class = "ek-res-cat-chip", tags$span(class = "ek-res-cat-dot is-dup"), "Duplicidad", tags$b(cat_dup))
                  ),
                  if (n_cur_res_e == 0) {
                    tags$div(
                      class = "ek-empty-state ek-fade-in",
                      tags$span(class = "ek-empty-status-pill is-ok", "Sin incidencias registradas"),
                      tags$h3(class = "ek-empty-title", "Sin errores en este filtro"),
                      tags$p(class = "ek-empty-desc", "Cuando se detecten o corrijan errores de Conteo o Fases en esta semana, aparecerán aquí con su detalle antes y después.")
                    )
                  } else {
                    DTOutput("tabla_audit_resumen_errores")
                  }
                )
              } else if (is_evaluadores) {
                if (subtab == "ranking") {
                  DTOutput("tabla_evals_ranking")
                } else if (subtab == "registro_originales") {
                  tagList(
                    tags$div(
                      class = "dig-click-hint",
                      tags$span(class = "ek-hint-dot is-warn"),
                      tags$span("Historial de errores originales detectados al consolidar o al corregir valores. Este registro alimenta el Consolidado de Errores por Evaluador incluso después de corregir la tabla Datos.")
                    ),
                    DTOutput("tabla_evals_registro_originales")
                  )
                } else {
                  tagList(
                    tags$div(
                      class = "dig-click-hint",
                      tags$span(class = "ek-hint-dot"),
                      tags$span("Reporte alimentado del Registro de Errores Originales + incidencias activas. Los errores corregidos en Datos permanecen contabilizados al evaluador.")
                    ),
                    DTOutput("tabla_evals_resumen")
                  )
                }
              } else {
                if (subtab == "datos") {
                  tagList(
                    tags$div(
                      class = "dig-click-hint",
                      tags$span(class = "ek-hint-dot"),
                      tags$span("Tabla principal de Datos. Muestra los valores actualizados y la columna Observación ('Actualizado por error de digitación', 'Fuera de fecha', etc.). Haz clic en cualquier fila para editar sus valores.")
                    ),
                    DTOutput("tabla_audit_datos")
                  )
                } else if (subtab == "digitacion") {
                  if (n_cur_dig == 0) {
                    tags$div(
                      class = "ek-empty-state ek-fade-in",
                      tags$span(class = "ek-empty-status-pill is-ok", "Sin observaciones"),
                      tags$h3(class = "ek-empty-title", "Sin errores de digitación"),
                      tags$p(class = "ek-empty-desc", paste0("No se detectaron diferencias críticas P1 vs P2 en la misma semana y válvula ni campos vacíos en ", if (is_flores) "Conteo de Flores" else "Conteo de Fases", "."))
                    )
                  } else {
                    tagList(
                      tags$div(
                        class = "dig-click-hint",
                        tags$span(class = "ek-hint-dot"),
                        tags$span("Validación P1 vs P2 dentro de la misma semana y válvula. Haz clic en cualquier fila u observación para ver el gráfico Total Órganos (P1 vs P2) y editar sus valores.")
                      ),
                      DTOutput("tabla_audit_digitacion")
                    )
                  }
                } else if (subtab == "mala_eval") {
                  umbral_act <- rv_audit$umbral_mala_eval
                  umbral_bar <- tags$div(
                    class = "mala-eval-toolbar",
                    tags$div(
                      class = "dig-click-hint",
                      tags$span(class = "ek-hint-dot is-warn"),
                      tags$span("Promedio agrupado por Módulo-Turno-Válvula comparado contra su registro histórico anterior. Haz clic en cualquier fila u observación para ver la tendencia y editar los puntos de la válvula.")
                    ),
                    tags$div(
                      class = "mala-eval-umbral-group",
                      tags$span(class = "mala-eval-umbral-lbl", "Umbral"),
                      lapply(c(30, 40, 50), function(u) {
                        tags$button(
                          type = "button",
                          class = paste0("btn-umbral-pill", if (identical(as.numeric(umbral_act), as.numeric(u))) " is-active" else ""),
                          onclick = sprintf("Shiny.setInputValue('mala_eval_umbral_sel', %d, {priority:'event'});", u),
                          paste0("≥ ", u, "%")
                        )
                      })
                    )
                  )
                  if (n_cur_mala == 0) {
                    tagList(
                      umbral_bar,
                      tags$div(
                        class = "ek-empty-state ek-fade-in",
                        tags$span(class = "ek-empty-status-pill is-ok", "Sin variaciones atípicas"),
                        tags$h3(class = "ek-empty-title", "Sin alertas de mala evaluación"),
                        tags$p(class = "ek-empty-desc", sprintf("Ninguna válvula agrupada en %s superó una variación ≥ %d%% frente a su evaluación histórica previa.", if (is_flores) "Conteo de Flores" else "Conteo de Fases", umbral_act))
                      )
                    )
                  } else {
                    tagList(
                      umbral_bar,
                      DTOutput("tabla_audit_mala_eval")
                    )
                  }
                } else if (subtab == "duplicidad") {
                  if (n_cur_dup == 0) {
                    tags$div(
                      class = "ek-empty-state ek-fade-in",
                      tags$span(class = "ek-empty-status-pill is-ok", "Limpio"),
                      tags$h3(class = "ek-empty-title", "Sin registros duplicados"),
                      tags$p(class = "ek-empty-desc", paste0("No existen puntos evaluados más de una vez en la misma fecha para ", if (is_flores) "Conteo de Flores" else "Conteo de Fases", "."))
                    )
                  } else {
                    tagList(
                      tags$div(
                        class = "dig-click-hint",
                        tags$span(class = "ek-hint-dot"),
                        tags$span("Haz clic en cualquier fila duplicada para corregir sus valores (ej. Punto 1/2 u órganos) o eliminar el reenvío duplicado.")
                      ),
                      DTOutput("tabla_audit_duplicidad")
                    )
                  }
                } else {
                  if (n_cur_res_e == 0) {
                    tags$div(
                      class = "ek-empty-state ek-fade-in",
                      tags$span(class = "ek-empty-status-pill is-ok", "Sin incidencias registradas"),
                      tags$h3(class = "ek-empty-title", "Sin historial de errores en este filtro"),
                      tags$p(class = "ek-empty-desc", "Cuando se detecten o corrijan errores en esta semana y labor, aparecerán aquí con su detalle antes y después.")
                    )
                  } else {
                    tagList(
                      tags$div(
                        class = "dig-click-hint",
                        tags$span(class = "ek-hint-dot"),
                        tags$span("Haz clic en cualquier fila para ver el detalle del error detectado y la comparación exacta de los cambios realizados.")
                      ),
                      DTOutput("tabla_audit_resumen_errores")
                    )
                  }
                }
              }
            )
          )
        )
      )
    }
    
    tab <- rv$active_tab
    
    # Pestaña: Mapa de Evaluaciones (Satelital KMZ · MapLibre GL)
    # El contenedor del mapa (#conteo-mapa-wrapper) permanece estable en el DOM al cambiar
    # Semana/Día/Módulo/Labor/Modo para actualizar a 60 FPS sin destruir el contexto WebGL.
    if (tab == "mapa") {
      return(
        tags$div(
          class = "ek-map-shell ek-fade-in",
          uiOutput("ui_mapa_toolbar"),
          tags$div(
            class = "ek-map-split-grid",
            tags$div(
              id = "conteo-mapa-wrapper",
              class = "ek-map-canvas-wrap ek-map-kmz-wrap",
              tags$div(id = "conteo-maplibre-el", class = "ek-maplibre-canvas"),
              tags$div(
                class = "ek-map-kmz-controls",
                tags$button(
                  id = "btn_conteo_mapa_mods", type = "button", class = "ek-kmz-btn is-active",
                  title = "Mostrar/ocultar sombreado y bordes de módulos", onclick = "window.conteoKmzToggleMods && window.conteoKmzToggleMods();",
                  "Módulos"
                ),
                tags$div(
                  class = "ek-kmz-deg-group",
                  tags$button(type = "button", class = "ek-kmz-deg-btn", title = "Girar -5°", onclick = "window.conteoKmzStepBearing && window.conteoKmzStepBearing(-5);", "−5°"),
                  tags$input(
                    id = "conteo-ml-deg-input", type = "number", min = "0", max = "360", step = "1", value = "57",
                    onchange = "window.conteoKmzSetBearing && window.conteoKmzSetBearing(this.value);",
                    class = "ek-kmz-deg-input"
                  ),
                  tags$span(class = "ek-kmz-deg-sym", "°"),
                  tags$button(type = "button", class = "ek-kmz-deg-btn", title = "Girar +5°", onclick = "window.conteoKmzStepBearing && window.conteoKmzStepBearing(5);", "+5°")
                ),
                tags$button(
                  id = "btn_conteo_mapa_reset", type = "button", class = "ek-kmz-btn",
                  title = "Centrar vista satelital", onclick = "window.conteoKmzRecenter && window.conteoKmzRecenter();",
                  "Centrar"
                ),
                tags$button(
                  id = "btn_conteo_mapa_fs", type = "button", class = "ek-kmz-btn",
                  title = "Ampliar a pantalla completa", onclick = "window.conteoKmzFullscreen && window.conteoKmzFullscreen();",
                  "Pantalla completa"
                )
              ),
              tags$div(id = "conteo-mapa-legend", class = "ek-map-legend-bar"),
              tags$div(id = "conteo-mapa-tooltip", class = "ek-map-tooltip")
            ),
            uiOutput("ui_mapa_side_panel")
          )
        )
      )
    }
    
    # Pestaña: Programación (siempre accesible)
    if (tab == "programacion") {
      req(rv_prog$data)
      return(tags$div(class = "table-scroll-container ek-fade-in", DTOutput("tabla_programacion")))
    }
    
    # Pestaña: Comparar TEST vs Producción Corregido (solo en entorno TEST)
    if (tab == "comparar_prod" && !ES_ENTORNO_PROD) {
      if (!is.null(rv_prod_ref$error)) {
        return(
          tags$div(
            class = "ek-empty-state ek-fade-in",
            tags$span(class = "ek-empty-status-pill is-warn", "Producción no disponible"),
            tags$h3(class = "ek-empty-title", "No se pudo leer Conteo_de_Fruta_2026.xlsx"),
            tags$p(class = "ek-empty-desc", rv_prod_ref$error),
            actionButton("btn_recargar_prod_cmp", "Reintentar lectura", class = "btn btn-primary")
          )
        )
      }
      if (is.null(rv_prod_ref$bd_raw)) {
        return(
          tags$div(
            class = "ek-empty-state ek-fade-in",
            tags$span(class = "ek-empty-status-pill", "Cargando referencia"),
            tags$h3(class = "ek-empty-title", "Leyendo Conteo_de_Fruta_2026.xlsx..."),
            tags$p(class = "ek-empty-desc", "Haz clic en el botón si no carga automáticamente."),
            actionButton("btn_recargar_prod_cmp", "Cargar Producción", class = "btn btn-primary")
          )
        )
      }
      
      res_c <- datos_comparacion_prod()
      req(!is.null(res_c))
      r_sum <- res_c$resumen
      sub_t <- if (!is.null(rv_prod_ref$subtab)) rv_prod_ref$subtab else "diferencias"
      
      # Opciones de fecha (últimas 15 fechas disponibles en Producción)
      f_all <- extraer_solo_fecha(rv_prod_ref$bd_raw$Fecha)
      f_all <- head(sort(unique(f_all[!is.na(f_all)]), decreasing = TRUE), 15)
      dias_es <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
      f_labels <- sprintf("%s %s", dias_es[lubridate::wday(f_all, week_start = 1)], format(f_all, "%d/%m/%Y"))
      f_choices <- stats::setNames(as.character(f_all), f_labels)
      f_sel_chr <- if (!is.null(res_c$fecha_sel) && !is.na(res_c$fecha_sel)) as.character(res_c$fecha_sel) else as.character(f_all[1])
      
      es_100_ok <- (r_sum$n_pendientes == 0L && r_sum$n_prod > 0L)
      
      return(
        tags$div(
          class = "ek-fade-in",
          style = "padding: 14px 16px;",
          # Barra superior de controles
          tags$div(
            style = "display: flex; flex-wrap: wrap; align-items: flex-end; justify-content: space-between; gap: 12px; margin-bottom: 14px; padding: 12px 14px; border: 1px solid var(--border-color); border-radius: 10px; background: var(--surface-subtle, #f8fafc);",
            tags$div(
              style = "display: flex; flex-wrap: wrap; align-items: flex-end; gap: 12px;",
              tags$div(
                style = "min-width: 210px;",
                selectInput(
                  inputId  = "cmp_prod_fecha_sel",
                  label    = tags$span(style = "font-size: 11.5px; font-weight: 600;", "Día a comparar:"),
                  choices  = f_choices,
                  selected = f_sel_chr,
                  width    = "220px"
                )
              ),
              tags$div(
                style = "min-width: 240px;",
                selectInput(
                  inputId  = "cmp_prod_fuente_test",
                  label    = tags$span(style = "font-size: 11.5px; font-weight: 600;", "Fuente TEST:"),
                  choices  = c(
                    "Automático (Subido en vivo o BD TEST)" = "auto",
                    "Solo archivo subido (en vivo)" = "solo_subido",
                    "Solo BD TEST guardada" = "solo_test_bd"
                  ),
                  selected = if (!is.null(rv_prod_ref$fuente_test)) rv_prod_ref$fuente_test else "auto",
                  width    = "260px"
                )
              )
            ),
            tags$div(
              style = "display: flex; align-items: center; gap: 10px;",
              tags$span(
                style = "font-size: 11.5px; color: var(--text-muted);",
                sprintf("Comparando contra: %s", res_c$fuente_usada)
              ),
              actionButton(
                "btn_recargar_prod_cmp",
                label = "Recargar Producción",
                class = "btn btn-default btn-sm"
              )
            )
          ),
          
          # Tarjetas KPI de paridad
          tags$div(
            style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(180px, 1fr)); gap: 10px; margin-bottom: 14px;",
            tags$div(
              style = "padding: 12px 14px; border: 1px solid var(--border-color); border-radius: 10px; background: #fff;",
              tags$div(style = "font-size: 11px; color: var(--text-muted); text-transform: uppercase; font-weight: 600;", "Producción (Corregido)"),
              tags$div(style = "font-size: 22px; font-weight: 700; margin-top: 2px;", format(r_sum$n_prod, big.mark = ",")),
              tags$div(style = "font-size: 11.5px; color: var(--text-muted);", "filas en Conteo_de_Fruta_2026.xlsx")
            ),
            tags$div(
              style = "padding: 12px 14px; border: 1px solid var(--border-color); border-radius: 10px; background: #fff;",
              tags$div(style = "font-size: 11px; color: var(--text-muted); text-transform: uppercase; font-weight: 600;", "TEST (Tu Conteo)"),
              tags$div(style = "font-size: 22px; font-weight: 700; margin-top: 2px;", format(r_sum$n_test, big.mark = ",")),
              tags$div(style = "font-size: 11.5px; color: var(--text-muted);", res_c$fuente_usada)
            ),
            tags$div(
              style = sprintf("padding: 12px 14px; border: 1px solid %s; border-radius: 10px; background: %s;", if (es_100_ok) "#bbf7d0" else "var(--border-color)", if (es_100_ok) "#f0fdf4" else "#fff"),
              tags$div(style = "font-size: 11px; color: var(--text-muted); text-transform: uppercase; font-weight: 600;", "Coincidencia Exacta"),
              tags$div(style = sprintf("font-size: 22px; font-weight: 700; margin-top: 2px; color: %s;", if (es_100_ok) "#15803d" else "#0f172a"), sprintf("%.1f%%", r_sum$pct_coincidencia)),
              tags$div(style = "font-size: 11.5px; color: var(--text-muted);", sprintf("%s de %s filas exactas", format(r_sum$n_exactos, big.mark = ","), format(r_sum$n_prod, big.mark = ",")))
            ),
            tags$div(
              style = sprintf("padding: 12px 14px; border: 1px solid %s; border-radius: 10px; background: %s;", if (es_100_ok) "#bbf7d0" else "#fecaca", if (es_100_ok) "#f0fdf4" else "#fef2f2"),
              tags$div(style = "font-size: 11px; color: var(--text-muted); text-transform: uppercase; font-weight: 600;", "Diferencias Pendientes"),
              tags$div(style = sprintf("font-size: 22px; font-weight: 700; margin-top: 2px; color: %s;", if (es_100_ok) "#15803d" else "#b91c1c"), format(r_sum$n_pendientes, big.mark = ",")),
              tags$div(style = "font-size: 11.5px; color: var(--text-muted);", if (es_100_ok) "¡100% idéntico a Producción!" else sprintf("%d dif · %d falt · %d sobr", r_sum$n_diferencias, r_sum$n_faltantes, r_sum$n_sobrantes))
            )
          ),
          
          # Sub-pestañas de categoría de diferencia
          tags$div(
            style = "display: flex; flex-wrap: wrap; gap: 8px; margin-bottom: 12px;",
            tags$button(
              type = "button",
              class = paste0("ek-map-seg-btn", if (sub_t == "diferencias") " is-active" else ""),
              onclick = "Shiny.setInputValue('cmp_prod_subtab_sel', 'diferencias', {priority:'event'});",
              sprintf("Diferencias de valores (%s)", format(r_sum$n_diferencias, big.mark = ","))
            ),
            tags$button(
              type = "button",
              class = paste0("ek-map-seg-btn", if (sub_t == "faltantes") " is-active" else ""),
              onclick = "Shiny.setInputValue('cmp_prod_subtab_sel', 'faltantes', {priority:'event'});",
              sprintf("Faltantes en TEST (%s)", format(r_sum$n_faltantes, big.mark = ","))
            ),
            tags$button(
              type = "button",
              class = paste0("ek-map-seg-btn", if (sub_t == "sobrantes") " is-active" else ""),
              onclick = "Shiny.setInputValue('cmp_prod_subtab_sel', 'sobrantes', {priority:'event'});",
              sprintf("Sobrantes / Extra en TEST (%s)", format(r_sum$n_sobrantes, big.mark = ","))
            ),
            tags$button(
              type = "button",
              class = paste0("ek-map-seg-btn", if (sub_t == "exactos") " is-active" else ""),
              onclick = "Shiny.setInputValue('cmp_prod_subtab_sel', 'exactos', {priority:'event'});",
              sprintf("Coinciden exactos (%s)", format(r_sum$n_exactos, big.mark = ","))
            )
          ),
          
          # Tabla de detalle
          tags$div(
            class = "table-scroll-container",
            DTOutput("tabla_comparar_prod")
          )
        )
      )
    }
    
    # Estado vacío si no se ha cargado archivo de conteo ni base histórica
    if (is.null(conteo_consolidado_activo())) {
      return(
        tags$div(
          class = "ek-empty-state",
          tags$span(class = "ek-empty-status-pill", "Sin archivo cargado"),
          tags$h3(class = "ek-empty-title", "Esperando reporte de Conteo"),
          tags$p(class = "ek-empty-desc", "Conecta la base histórica o sube un reporte semanal (.xlsx, .xls) para iniciar la auditoría."),
          tags$button(type = "button", class = "ek-bar-btn is-primary", onclick = "toggleUploadCard(false);",
                      "Subir reporte semanal")
        )
      )
    }
    
    # Pestaña: Fuera de Fecha
    if (tab == "fuera_fecha") {
      df_ff <- datos_fuera_fecha()
      fechas_arch_ff <- fechas_archivo_subido()
      hay_archivo_ff <- length(fechas_arch_ff) > 0
      solo_arch_ff   <- es_alcance_archivo_activo()
      es_subido_ff   <- (!is.null(rv$processed_data) && nrow(rv$processed_data) > 0) || length(rv$fechas_ultimo_archivo) > 0
      fechas_ff_lbl  <- if (length(fechas_arch_ff) == 1) {
        format(fechas_arch_ff[1], "%d/%m")
      } else if (length(fechas_arch_ff) > 1) {
        paste0(format(min(fechas_arch_ff), "%d/%m"), "–", format(max(fechas_arch_ff), "%d/%m"))
      } else ""
      pref_ff_lbl <- if (es_subido_ff) "Día subido" else "Hoy"
      
      barra_switch_ff <- if (hay_archivo_ff) {
        tags$div(
          class = "audit-subtabs-bar",
          tags$div(
            class = "ek-map-segmented",
            actionButton(
              "btn_ff_alcance_archivo",
              label = if (nzchar(fechas_ff_lbl)) paste0(pref_ff_lbl, " (", fechas_ff_lbl, ")") else pref_ff_lbl,
              class = paste0("ek-map-seg-btn", if (solo_arch_ff) " is-active" else "")
            ),
            actionButton(
              "btn_ff_alcance_semana",
              label = "Semana completa",
              class = paste0("ek-map-seg-btn", if (!solo_arch_ff) " is-active" else "")
            )
          ),
          tags$span(
            class = "audit-subtabs-context",
            if (solo_arch_ff) sprintf("Mostrando fuera de fecha del archivo subido (%s)", fechas_ff_lbl) else "Mostrando fuera de fecha de toda la semana"
          )
        )
      }
      
      if (nrow(df_ff) == 0) {
        return(
          tags$div(
            class = "ek-fade-in",
            barra_switch_ff,
            tags$div(
              class = "ek-empty-state",
              tags$span(class = "ek-empty-status-pill is-ok", "Al día"),
              tags$h3(class = "ek-empty-title", "Sin registros fuera de fecha"),
              tags$p(class = "ek-empty-desc", if (solo_arch_ff) "Todas las evaluaciones del día subido ingresaron dentro del horario de cierre." else "Todas las evaluaciones ingresaron dentro del horario de cierre (17:30 con equipo · 18:30 sin equipo).")
            )
          )
        )
      } else {
        return(
          tags$div(
            class = "table-scroll-container ek-fade-in",
            barra_switch_ff,
            tags$div(
              class = "dig-click-hint",
              style = "margin: 10px 14px 4px 14px;",
              tags$span(class = "ek-hint-dot is-warn"),
              tags$span("Haz clic en cualquier fila para editar su fecha, ubicación (Módulo/Turno/Válvula/Punto) o eliminar un registro duplicado/erróneo.")
            ),
            DTOutput("tabla_fuera_fecha")
          )
        )
      }
    }
    
    # Pestaña unificada: Validación (centro único de incidencias de Fase 1)
    if (tab == "validacion") {
      sub_v <- rv$validacion_subtab
      if (is.null(sub_v) || !sub_v %in% c("faltante", "sobrante", "valv_futuro", "fuera_fecha", "eval_no_asignado", "resumen_f1")) {
        sub_v <- "faltante"
      }
      
      fechas_arch <- fechas_archivo_subido()
      hay_archivo <- length(fechas_arch) > 0
      solo_arch   <- es_alcance_archivo_activo()
      es_subido_v <- (!is.null(rv$processed_data) && nrow(rv$processed_data) > 0) || length(rv$fechas_ultimo_archivo) > 0
      fechas_arch_lbl <- if (length(fechas_arch) == 1) {
        format(fechas_arch[1], "%d/%m")
      } else if (length(fechas_arch) > 1) {
        paste0(format(min(fechas_arch), "%d/%m"), "–", format(max(fechas_arch), "%d/%m"))
      } else ""
      pref_v_lbl <- if (es_subido_v) "Día subido" else "Hoy"
      
      df_falt    <- datos_val_faltante()
      df_sobr    <- datos_val_sobrante()
      df_eval_na <- datos_eval_no_asignado()
      df_valv_f  <- datos_valv_sin_prog_futuro()
      df_ff_v    <- datos_fuera_fecha()
      
      n_falt    <- nrow(df_falt)
      n_sobr    <- nrow(df_sobr)
      n_eval_na <- nrow(df_eval_na)
      n_valv_f  <- nrow(df_valv_f)
      n_ff_v    <- nrow(df_ff_v)
      n_bloq    <- n_falt + n_sobr + n_valv_f
      
      cuerpo_val <- if (sub_v == "faltante") {
        if (n_falt == 0) {
          tags$div(
            class = "ek-empty-state ek-fade-in",
            tags$span(class = "ek-empty-status-pill is-ok", "100% completado"),
            tags$h3(class = "ek-empty-title", "Sin válvulas faltantes"),
            tags$p(class = "ek-empty-desc", if (solo_arch) "Todas las válvulas programadas de las fechas del archivo subido están completas." else "Todas las válvulas programadas exigibles hasta el corte horario fueron ejecutadas sin pendientes.")
          )
        } else {
          tags$div(class = "table-scroll-container ek-fade-in", DTOutput("tabla_faltante"))
        }
      } else if (sub_v == "sobrante") {
        if (n_sobr == 0) {
          tags$div(
            class = "ek-empty-state ek-fade-in",
            tags$span(class = "ek-empty-status-pill is-ok", "Sin excedentes"),
            tags$h3(class = "ek-empty-title", "Sin puntos sobrantes"),
            tags$p(class = "ek-empty-desc", "Ninguna válvula registra más puntos de los definidos en la programación (incluyendo puntos repetidos).")
          )
        } else {
          tags$div(
            class = "table-scroll-container ek-fade-in",
            tags$div(
              class = "dig-click-hint",
              style = "margin: 10px 14px 4px 14px;",
              tags$span(class = "ek-hint-dot is-warn"),
              tags$span("Válvulas con más puntos ejecutados de los programados (incluye puntos repetidos). Haz clic en cualquier fila para ver todos sus puntos y editar o eliminar el sobrante.")
            ),
            DTOutput("tabla_sobrante")
          )
        }
      } else if (sub_v == "eval_no_asignado") {
        if (n_eval_na == 0) {
          tags$div(
            class = "ek-empty-state ek-fade-in",
            tags$span(class = "ek-empty-status-pill is-ok", "100% asignado"),
            tags$h3(class = "ek-empty-title", "Sin evaluadores no asignados"),
            tags$p(class = "ek-empty-desc", if (solo_arch) "Todos los registros del archivo subido fueron evaluados por el responsable designado." else "Todas las válvulas fueron evaluadas por el responsable designado en la programación.")
          )
        } else {
          tags$div(
            class = "table-scroll-container ek-fade-in",
            tags$div(
              class = "dig-click-hint",
              style = "margin: 10px 14px 4px 14px;",
              tags$span(class = "ek-hint-dot is-warn"),
              tags$span("No bloquea la consolidación. Al consolidar se guarda automáticamente como error de Mala Programación atribuido al Líder de Módulo. Haz clic en cualquier fila si deseas editarla.")
            ),
            DTOutput("tabla_eval_no_asignado")
          )
        }
      } else if (sub_v == "fuera_fecha") {
        if (n_ff_v == 0) {
          tags$div(
            class = "ek-empty-state ek-fade-in",
            tags$span(class = "ek-empty-status-pill is-ok", "Al día"),
            tags$h3(class = "ek-empty-title", "Sin registros fuera de fecha"),
            tags$p(class = "ek-empty-desc", if (solo_arch) "Todas las evaluaciones del día subido ingresaron dentro del horario de cierre." else "Todas las evaluaciones ingresaron dentro del horario de cierre (17:30 con equipo · 18:30 sin equipo).")
          )
        } else {
          tags$div(
            class = "table-scroll-container ek-fade-in",
            tags$div(
              class = "dig-click-hint",
              style = "margin: 10px 14px 4px 14px;",
              tags$span(class = "ek-hint-dot is-warn"),
              tags$span("Registros enviados fuera de su fecha o pasada la hora de cierre (17:30 con equipo · 18:30 sin equipo). Haz clic en cualquier fila para editar o eliminar.")
            ),
            DTOutput("tabla_fuera_fecha")
          )
        }
      } else if (sub_v == "resumen_f1") {
        n_res_f1_cur <- nrow(datos_resumen_errores_f1_display())
        if (n_res_f1_cur == 0) {
          tags$div(
            class = "ek-empty-state ek-fade-in",
            tags$span(class = "ek-empty-status-pill is-ok", "Sin incidencias registradas"),
            tags$h3(class = "ek-empty-title", "Sin historial de errores de Fase 1"),
            tags$p(class = "ek-empty-desc", "Cuando corrijas, elimines o consolides errores de Fase 1 (ubicación, variedad, sin programación, sobrantes, fuera de fecha o mala programación), aparecerán aquí con su detalle antes y después.")
          )
        } else {
          tags$div(
            class = "table-scroll-container ek-fade-in",
            tags$div(
              class = "dig-click-hint",
              style = "margin: 10px 14px 4px 14px;",
              tags$span(class = "ek-hint-dot"),
              tags$span("Historial de errores de Fase 1. Haz clic en cualquier fila para ver qué estuvo mal y qué cambio se realizó.")
            ),
            DTOutput("tabla_val_resumen_f1")
          )
        }
      } else {
        if (n_valv_f == 0) {
          tags$div(
            class = "ek-empty-state ek-fade-in",
            tags$span(class = "ek-empty-status-pill is-ok", "100% válido"),
            tags$h3(class = "ek-empty-title", "Sin errores de ubicación, variedad ni días futuros"),
            tags$p(class = "ek-empty-desc", "Todos los registros coinciden con el mapa de campo (Módulo/Turno/Válvula/Variedad), la programación vigente y la fecha actual.")
          )
        } else {
          tags$div(
            class = "table-scroll-container ek-fade-in",
            tags$div(
              class = "dig-click-hint",
              style = "margin: 10px 14px 4px 14px;",
              tags$span(class = "ek-hint-dot is-warn"),
              tags$span("Errores de ubicación (turno/válvula inexistente en mapa), variedad que no corresponde a la válvula, válvulas sin programación, reevaluadas en otro día o fechas futuras. Haz clic en cualquier fila para corregir (incluyendo Variedad) o eliminar.")
            ),
            DTOutput("tabla_valv_futuro")
          )
        }
      }
      
      n_res_f1 <- nrow(datos_resumen_errores_f1_display())
      
      return(
        tags$div(
          class = "ek-fade-in",
          tags$div(
            class = "audit-subtabs-bar",
            tags$div(
              class = "audit-subtabs-group",
              actionButton(
                "btn_val_subtab_faltante",
                label = tagList(
                  tags$span("Faltante"),
                  tags$span(class = "audit-subtab-badge", format(n_falt, big.mark = ","))
                ),
                class = paste0("btn-audit-subtab is-error-tab", if (n_falt == 0) " is-zero" else "", if (sub_v == "faltante") " is-active" else "")
              ),
              actionButton(
                "btn_val_subtab_sobrante",
                label = tagList(
                  tags$span("Sobrante"),
                  tags$span(class = "audit-subtab-badge", format(n_sobr, big.mark = ","))
                ),
                class = paste0("btn-audit-subtab is-mala-eval-tab", if (n_sobr == 0) " is-zero" else "", if (sub_v == "sobrante") " is-active" else "")
              ),
              actionButton(
                "btn_val_subtab_valv_futuro",
                label = tagList(
                  tags$span("Ubicación / Variedad / Futuro"),
                  tags$span(class = "audit-subtab-badge", format(n_valv_f, big.mark = ","))
                ),
                class = paste0("btn-audit-subtab is-dup-tab", if (n_valv_f == 0) " is-zero" else "", if (sub_v == "valv_futuro") " is-active" else "")
              ),
              actionButton(
                "btn_val_subtab_fuera_fecha",
                label = tagList(
                  tags$span("Fuera de Fecha"),
                  tags$span(class = "audit-subtab-badge", format(n_ff_v, big.mark = ","))
                ),
                class = paste0("btn-audit-subtab is-mala-eval-tab", if (n_ff_v == 0) " is-zero" else "", if (sub_v == "fuera_fecha") " is-active" else "")
              ),
              actionButton(
                "btn_val_subtab_eval_no_asig",
                label = tagList(
                  tags$span("Eval. No Asignado"),
                  tags$span(class = "audit-subtab-badge", format(n_eval_na, big.mark = ","))
                ),
                class = paste0("btn-audit-subtab is-noprog-tab", if (n_eval_na == 0) " is-zero" else "", if (sub_v == "eval_no_asignado") " is-active" else "")
              ),
              actionButton(
                "btn_val_subtab_resumen_f1",
                label = tagList(
                  tags$span("Resumen de Errores"),
                  tags$span(class = "audit-subtab-badge", format(n_res_f1, big.mark = ","))
                ),
                class = paste0("btn-audit-subtab", if (n_res_f1 == 0) " is-zero" else "", if (sub_v == "resumen_f1") " is-active" else "")
              )
            ),
            tags$div(
              style = "display:flex; align-items:center; gap:10px; flex-wrap:wrap;",
              if (hay_archivo) {
                tags$div(
                  class = "ek-map-segmented",
                  actionButton(
                    "btn_val_alcance_archivo",
                    label = if (nzchar(fechas_arch_lbl)) paste0(pref_v_lbl, " (", fechas_arch_lbl, ")") else pref_v_lbl,
                    class = paste0("ek-map-seg-btn", if (solo_arch) " is-active" else "")
                  ),
                  actionButton(
                    "btn_val_alcance_semana",
                    label = "Semana completa",
                    class = paste0("ek-map-seg-btn", if (!solo_arch) " is-active" else "")
                  )
                )
              },
              tags$span(
                class = "audit-subtabs-context",
                style = if (n_bloq == 0) "color:#047857; font-weight:600;" else "color:#B91C1C; font-weight:600;",
                if (n_bloq == 0) {
                  "0 bloqueos · Listo para consolidar"
                } else {
                  sprintf("%s incidencias bloquean Consolidar", format(n_bloq, big.mark = ","))
                }
              )
            )
          ),
          cuerpo_val
        )
      )
    }
    
    # Pestaña: Errores por Evaluador
    if (tab == "errores") {
      fechas_arch_e <- fechas_archivo_subido()
      hay_archivo_e <- length(fechas_arch_e) > 0
      solo_arch_e   <- es_alcance_archivo_activo()
      es_subido_e   <- (!is.null(rv$processed_data) && nrow(rv$processed_data) > 0) || length(rv$fechas_ultimo_archivo) > 0
      fechas_e_lbl  <- if (length(fechas_arch_e) == 1) {
        format(fechas_arch_e[1], "%d/%m")
      } else if (length(fechas_arch_e) > 1) {
        paste0(format(min(fechas_arch_e), "%d/%m"), "–", format(max(fechas_arch_e), "%d/%m"))
      } else ""
      pref_e_lbl <- if (es_subido_e) "Día subido" else "Hoy"
      
      barra_switch_e <- if (hay_archivo_e) {
        tags$div(
          class = "audit-subtabs-bar",
          tags$div(
            class = "ek-map-segmented",
            actionButton(
              "btn_err_alcance_archivo",
              label = if (nzchar(fechas_e_lbl)) paste0(pref_e_lbl, " (", fechas_e_lbl, ")") else pref_e_lbl,
              class = paste0("ek-map-seg-btn", if (solo_arch_e) " is-active" else "")
            ),
            actionButton(
              "btn_err_alcance_semana",
              label = "Semana completa",
              class = paste0("ek-map-seg-btn", if (!solo_arch_e) " is-active" else "")
            )
          ),
          tags$span(
            class = "audit-subtabs-context",
            if (solo_arch_e) sprintf("Resumen de errores del día subido (%s)", fechas_e_lbl) else "Resumen de errores de toda la semana"
          )
        )
      }
      
      return(
        tags$div(
          class = "table-scroll-container ek-fade-in",
          barra_switch_e,
          DTOutput("tabla_errores")
        )
      )
    }
    
    # Pestaña: Datos (con conmutador Archivo subido vs Toda la información)
    hay_archivo_d <- !is.null(rv$processed_data) && nrow(rv$processed_data) > 0
    solo_arch_d   <- es_datos_archivo_activo()
    fechas_arch_d <- fechas_archivo_subido()
    fechas_d_lbl  <- if (length(fechas_arch_d) == 1) {
      format(fechas_arch_d[1], "%d/%m")
    } else if (length(fechas_arch_d) > 1) {
      paste0(format(min(fechas_arch_d), "%d/%m"), "–", format(max(fechas_arch_d), "%d/%m"))
    } else ""
    n_arch_d <- if (hay_archivo_d) nrow(aplicar_filtros_master_conteo(rv$processed_data)) else 0L
    n_todo_d <- nrow(datos_filtrados())
    
    tags$div(
      class = "ek-fade-in",
      if (hay_archivo_d) {
        tags$div(
          class = "audit-subtabs-bar",
          tags$div(
            class = "ek-map-segmented",
            actionButton(
              "btn_datos_alcance_archivo",
              label = sprintf("Archivo subido%s (%s)", if (nzchar(fechas_d_lbl)) paste0(" ", fechas_d_lbl) else "", format(n_arch_d, big.mark = ",")),
              class = paste0("ek-map-seg-btn", if (solo_arch_d) " is-active" else "")
            ),
            actionButton(
              "btn_datos_alcance_todo",
              label = sprintf("Toda la información (%s)", format(n_todo_d, big.mark = ",")),
              class = paste0("ek-map-seg-btn", if (!solo_arch_d) " is-active" else "")
            )
          ),
          tags$span(
            class = "audit-subtabs-context",
            if (solo_arch_d) {
              if (coalesce(rv$lote_omitidos_n, 0L) > 0L) {
                sprintf("Mostrando solo los %s registros nuevos/diferentes (%s ya consolidados omitidos) · Clic en cualquier fila para editar",
                        format(n_arch_d, big.mark = ","), format(rv$lote_omitidos_n, big.mark = ","))
              } else {
                paste0("Mostrando solo el Excel cargado (", coalesce(rv$filename, "archivo"), ") · Clic en cualquier fila para editar")
              }
            } else {
              "Mostrando toda la semana (RDS consolidado + archivo subido) · Clic en cualquier fila para editar"
            }
          )
        )
      },
      tags$div(class = "table-scroll-container", DTOutput("tabla_datos"))
    )
  })
  
  # ----------------------------------------------------------------------------
  # RENDERIZADO DE TABLAS DT CON DATATABLES
  # ----------------------------------------------------------------------------
  
  # 1. Pestaña: Fuera de Fecha (Regla 6:30 PM)
  output$tabla_fuera_fecha <- renderDT({
    req(datos_fuera_fecha())
    df <- datos_fuera_fecha()
    
    datatable(
      df,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        order = list(list(6, "desc")),
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar fuera de fecha:",
          searchPlaceholder = "Filtrar por evaluador, DNI, módulo...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros fuera de fecha (clic en fila para editar/eliminar)",
          infoEmpty = "Sin registros fuera de fecha",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    ) %>%
      formatStyle("Responsable (Evaluador)", fontWeight = "600", color = "#0F172A") %>%
      formatStyle(
        "Equipo",
        backgroundColor = styleEqual(c("Sí (17:30)", "No (18:30)"), c("#ECFDF5", "#F8FAFC")),
        color = styleEqual(c("Sí (17:30)", "No (18:30)"), c("#047857", "#475569")),
        fontWeight = "600"
      ) %>%
      formatStyle(
        "Día Programado",
        backgroundColor = styleEqual(c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes"), c("#ECFDF5", "#FFFBEB", "#FEF2F2", "#EFF6FF", "#F8FAFC")),
        color = styleEqual(c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes"), c("#047857", "#B45309", "#B91C1C", "#1D4ED8", "#475569")),
        fontWeight = "700"
      ) %>%
      formatStyle("Motivo Fuera de Fecha", color = "#B45309", backgroundColor = "#FFFBEB", fontWeight = "600") %>%
      formatStyle("Retraso", color = "#DC2626", fontWeight = "700")
  })
  
  # 2. Pestaña: Faltante
  output$tabla_faltante <- renderDT({
    req(datos_val_faltante())
    df <- datos_val_faltante()
    
    datatable(
      df,
      rownames = FALSE,
      class = "compact stripe hover",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en faltantes:",
          searchPlaceholder = "Filtrar por responsable, DNI, válvula...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ válvulas faltantes",
          infoEmpty = "Sin faltantes",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    ) %>%
      formatStyle("Responsable Programado", fontWeight = "600", color = "#0F172A") %>%
      formatStyle(
        "Día Programado",
        backgroundColor = styleEqual(c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes"), c("#ECFDF5", "#FFFBEB", "#FEF2F2", "#EFF6FF", "#F8FAFC")),
        color = styleEqual(c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes"), c("#047857", "#B45309", "#B91C1C", "#1D4ED8", "#475569")),
        fontWeight = "700"
      ) %>%
      formatStyle("Tipo de Faltante", color = "#DC2626", backgroundColor = "#FEF2F2", fontWeight = "600")
  })
  
  # 2A-BIS. Pestaña: Sobrante (más puntos ejecutados que los programados)
  output$tabla_sobrante <- renderDT({
    req(datos_val_sobrante())
    df <- datos_val_sobrante()
    
    datatable(
      df,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en sobrantes:",
          searchPlaceholder = "Filtrar por responsable, DNI, válvula...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ válvulas con puntos sobrantes (clic en fila para editar/eliminar)",
          infoEmpty = "Sin sobrantes",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    ) %>%
      formatStyle("Responsable Programado", fontWeight = "600", color = "#0F172A") %>%
      formatStyle(
        "Día Programado",
        backgroundColor = styleEqual(c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes"), c("#ECFDF5", "#FFFBEB", "#FEF2F2", "#EFF6FF", "#F8FAFC")),
        color = styleEqual(c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes"), c("#047857", "#B45309", "#B91C1C", "#1D4ED8", "#475569")),
        fontWeight = "700"
      ) %>%
      formatStyle("Tipo de Sobrante", color = "#B45309", backgroundColor = "#FFFBEB", fontWeight = "600") %>%
      formatStyle("Puntos Ejecutados", color = "#B45309", fontWeight = "700")
  })
  
  # Helper DT compartido para sub-pestañas de Validación (Eval. No Asignado / Válvula sin Prog. / Futuro)
  render_dt_noprog_f1 <- function(df, info_lbl, empty_lbl) {
    dt <- datatable(
      df,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar incidencia:",
          searchPlaceholder = "Filtrar por motivo, día, evaluador o válvula...",
          lengthMenu = "Mostrar _MENU_",
          info = paste0("Mostrando _START_ a _END_ de _TOTAL_ ", info_lbl, " (clic en fila para editar/eliminar)"),
          infoEmpty = empty_lbl,
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
    if ("Categoría Error" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Categoría Error",
        backgroundColor = styleEqual(
          c("Día Posterior a Hoy", "Ubicación Inválida", "Variedad Inválida", "Reevaluado en Otro Día", "Sin Fecha Registro / Subida", "Válvula Sin Programación", "Mala Programación (Líder)", "Evaluador Sin Programación", "Sin Programación"),
          c("#FEE2E2", "#FEE2E2", "#F3E8FF", "#FCE7F3", "#FEE2E2", "#FEF3C7", "#FFEDD5", "#FFEDD5", "#FEF3C7")
        ),
        color = styleEqual(
          c("Día Posterior a Hoy", "Ubicación Inválida", "Variedad Inválida", "Reevaluado en Otro Día", "Sin Fecha Registro / Subida", "Válvula Sin Programación", "Mala Programación (Líder)", "Evaluador Sin Programación", "Sin Programación"),
          c("#991B1B", "#991B1B", "#7E22CE", "#BE185D", "#991B1B", "#92400E", "#C2410C", "#C2410C", "#92400E")
        ),
        fontWeight = "700"
      )
    }
    if ("Motivo Error" %in% names(df)) {
      dt <- dt %>% formatStyle("Motivo Error", color = "#B91C1C", fontWeight = "600")
    }
    if ("Evaluador" %in% names(df)) {
      dt <- dt %>% formatStyle("Evaluador", fontWeight = "600", color = "#0F172A")
    }
    if ("Responsable Programado" %in% names(df)) {
      dt <- dt %>% formatStyle("Responsable Programado", fontWeight = "600", color = "#047857")
    }
    dt
  }
  
  # 2B. Sub-pestaña Validación: Eval. No Asignado
  output$tabla_eval_no_asignado <- renderDT({
    req(datos_eval_no_asignado())
    render_dt_noprog_f1(
      datos_eval_no_asignado(),
      info_lbl  = "registros con evaluador no asignado",
      empty_lbl = "Sin evaluadores no asignados"
    )
  })
  
  # 2C. Sub-pestaña Validación: Válvula sin Programación / Día Futuro
  output$tabla_valv_futuro <- renderDT({
    req(datos_valv_sin_prog_futuro())
    render_dt_noprog_f1(
      datos_valv_sin_prog_futuro(),
      info_lbl  = "registros sin programación / día futuro",
      empty_lbl = "Sin válvulas fuera de programación ni días futuros"
    )
  })

  # 3. Pestaña: Errores por Evaluador
  output$tabla_errores <- renderDT({
    req(datos_errores_evaluador())
    df <- datos_errores_evaluador()
    
    datatable(
      df,
      rownames = FALSE,
      class = "compact stripe hover",
      options = list(
        pageLength = 20,
        lengthMenu = list(c(15, 20, 50, 100), c("15 filas", "20 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        order = list(list(9, "desc"), list(4, "desc")),
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar evaluador:",
          searchPlaceholder = "Buscar por nombre, DNI o líder...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ evaluadores auditados",
          infoEmpty = "Sin evaluadores registrados",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    ) %>%
      formatStyle("Responsable", fontWeight = "600", color = "#0F172A") %>%
      formatStyle(
        "Equipo",
        backgroundColor = styleEqual(c("Si", "No"), c("#ECFDF5", "#F8FAFC")),
        color = styleEqual(c("Si", "No"), c("#047857", "#475569")),
        fontWeight = "600"
      ) %>%
      formatStyle("Total Errores", fontWeight = "700", color = "#991B1B") %>%
      formatStyle(
        "Nivel de Incidencia",
        backgroundColor = styleEqual(c("Crítico", "Alto", "Medio", "Sin errores"), c("#FEF2F2", "#FFFBEB", "#EFF6FF", "#F0FDF4")),
        color = styleEqual(c("Crítico", "Alto", "Medio", "Sin errores"), c("#991B1B", "#B45309", "#1D4ED8", "#15803D")),
        fontWeight = "700"
      )
  })
  
  # 4. Pestaña: Datos (Conteo Procesado + TOTAL ORGANOS y Observación)
  output$tabla_datos <- renderDT({
    req(datos_tabla_datos())
    df <- datos_tabla_datos()
    
    obs_vec <- if ("Observación" %in% names(df)) {
      v <- trimws(as.character(df$`Observación`))
      ifelse(is.na(v) | v == "NA", "", v)
    } else rep("", nrow(df))
    tot_vec <- if ("TOTAL ORGANOS" %in% names(df)) {
      suppressWarnings(as.numeric(df$`TOTAL ORGANOS`))
    } else round(calcular_total_organos_bd(df), 1)
    
    df_disp <- df %>%
      transmute(
        `Fecha de Evaluación` = as.character(`Fecha de Evaluación`),
        `Fecha de Registro`   = as.character(`Fecha de Registro`),
        `Fecha de Subida`     = as.character(`Fecha de Subida`),
        `DNI`                 = as.character(DNI),
        `Nombres`             = as.character(Nombres),
        `Módulo`              = as.character(Modulo),
        `Turno`               = suppressWarnings(as.numeric(Turno)),
        `Válvula`             = suppressWarnings(as.numeric(Valvula)),
        `Variedad`            = as.character(Variedad),
        `Punto`               = suppressWarnings(as.integer(Punto)),
        `Evaluación`          = as.character(`Evaluación`),
        `Botones Florales`    = suppressWarnings(as.numeric(`Botones Florales`)),
        `Flores`              = suppressWarnings(as.numeric(Flores)),
        `Bayas Pequeñas`      = suppressWarnings(as.numeric(`Bayas Pequeñas`)),
        `Bayas Grandes Verdes`= suppressWarnings(as.numeric(`Bayas Grandes Verdes`)),
        `Fase 1`              = suppressWarnings(as.numeric(`Fase 1`)),
        `Fase 2`              = suppressWarnings(as.numeric(`Fase 2`)),
        `Bayas Cremas`        = suppressWarnings(as.numeric(`Bayas Cremas`)),
        `Bayas Maduras`       = suppressWarnings(as.numeric(`Bayas Maduras`)),
        `Bayas Cosechables`   = suppressWarnings(as.numeric(`Bayas Cosechables`)),
        `Yemas Hinchadas`     = suppressWarnings(as.numeric(`Yemas Hinchadas`)),
        `TOTAL ORGANOS`       = tot_vec,
        `Observación`         = obs_vec
      )
    
    datatable(
      df_disp,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en datos:",
          searchPlaceholder = "Filtrar por cualquier texto u observación...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros (clic en fila para editar)",
          infoEmpty = "Sin registros disponibles",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    ) %>%
      formatStyle("Nombres", fontWeight = "600", color = "#0F172A") %>%
      formatStyle("Evaluación", fontWeight = "600", color = "#0369A1") %>%
      formatStyle("TOTAL ORGANOS", fontWeight = "700", color = "#0F172A") %>%
      formatStyle("Observación", fontWeight = "600", color = "#B45309")
  })
  
  # 5. Pestaña: Programación & Trabajadores (Consolidado)
  output$tabla_programacion <- renderDT({
    req(programacion_filtrada())
    df_p <- programacion_filtrada() %>%
      transmute(
        Semana,
        `Día Programado` = Dia_Programado,
        `Fecha Programada` = as.character(Fecha_Programada),
        Módulo = Modulo,
        Turno,
        Válvula = Valvula,
        Variedad,
        Labor,
        `DNI / Código` = DNI_o_Codigo,
        Trabajador,
        `Equipo` = coalesce(Equipo, "No"),
        `Líder Módulo` = Lider_Modulo,
        Origen
      )
    
    datatable(
      df_p,
      rownames = FALSE,
      class = "compact stripe hover",
      options = list(
        pageLength = 20,
        lengthMenu = list(c(15, 20, 50, 100), c("15 filas", "20 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        order = list(list(0, "desc"), list(2, "asc"), list(3, "asc")),
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en programación:",
          searchPlaceholder = "Filtrar por trabajador, labor, día, módulo...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ asignaciones",
          infoEmpty = "Sin asignaciones disponibles",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    ) %>%
      formatStyle("Trabajador", fontWeight = "600", color = "#0F172A") %>%
      formatStyle(
        "Equipo",
        backgroundColor = styleEqual(c("Si", "No"), c("#ECFDF5", "#F8FAFC")),
        color = styleEqual(c("Si", "No"), c("#047857", "#475569")),
        fontWeight = "600"
      ) %>%
      formatStyle(
        "Día Programado",
        backgroundColor = styleEqual(c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes"), c("#ECFDF5", "#FFFBEB", "#FEF2F2", "#EFF6FF", "#F8FAFC")),
        color = styleEqual(c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes"), c("#047857", "#B45309", "#B91C1C", "#1D4ED8", "#475569")),
        fontWeight = "700"
      ) %>%
      formatStyle(
        "Origen",
        color = styleEqual(c("OneDrive (Semana Actual)", "Red G: (Histórico)"), c("#15803D", "#475569")),
        backgroundColor = styleEqual(c("OneDrive (Semana Actual)", "Red G: (Histórico)"), c("#F0FDF4", "#F8FAFC")),
        fontWeight = "600"
      )
  })
  
  # ----------------------------------------------------------------------------
  # RENDERIZADO DE TABLAS DT PARA FASE 2: AUDITORÍA DETALLADA
  # ----------------------------------------------------------------------------
  
  # 1. Pestaña: Datos (BD específica de Conteo o Fase)
  output$tabla_audit_datos <- renderDT({
    is_flores <- (rv_audit$labor == "flores")
    df <- if (is_flores) datos_flores_bd() else datos_fases_bd()
    req(df)
    
    dt <- datatable(
      df,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en datos:",
          searchPlaceholder = "Filtrar por texto u observación...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros (clic en fila para editar)",
          infoEmpty = "Sin registros disponibles",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    ) %>%
      formatStyle("Nombres", fontWeight = "600", color = "#0F172A") %>%
      formatStyle("TOTAL ORGANOS", fontWeight = "700", color = if (is_flores) "#15803D" else "#0284C7")
    if ("Observación" %in% names(df)) {
      dt <- dt %>% formatStyle("Observación", fontWeight = "600", color = "#B45309")
    }
    dt
  }, server = FALSE)
  
  # 2. Pestaña: Error de Digitación (Valores atípicos, plantas en 0, formato)
  output$tabla_audit_digitacion <- renderDT({
    is_flores <- (rv_audit$labor == "flores")
    df <- if (is_flores) datos_flores_digitacion_display() else datos_fases_digitacion_display()
    req(df)
    
    idx_res_err <- which(names(df) == "Resumen Error") - 1L
    col_defs_dig <- if (length(idx_res_err) == 1L) {
      list(list(
        targets = idx_res_err,
        render = DT::JS(
          "function(data, type, row, meta) {",
          "  if (type === 'display' && data && data.length > 62) {",
          "    var esc = String(data).replace(/\"/g, '&quot;');",
          "    return '<span title=\"' + esc + '\" style=\"cursor:help;\">' + data.substr(0, 62) + '…</span>';",
          "  }",
          "  return data;",
          "}"
        )
      ))
    } else NULL
    
    dt <- datatable(
      df,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        columnDefs = col_defs_dig,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en inconsistencias:",
          searchPlaceholder = "Filtrar por válvula, variable o evaluador...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ válvulas con error (clic en una fila para ver puntos y editar)",
          infoEmpty = "Sin inconsistencias de digitación",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
    
    if ("Severidad" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Severidad",
        backgroundColor = styleEqual(
          c("Alta (Error)", "Alta", "Media", "Observación", "Baja"),
          c("#FEE2E2", "#FEE2E2", "#FEF3C7", "#E0F2FE", "#F1F5F9")
        ),
        color = styleEqual(
          c("Alta (Error)", "Alta", "Media", "Observación", "Baja"),
          c("#991B1B", "#991B1B", "#92400E", "#0369A1", "#475569")
        ),
        fontWeight = "700"
      )
    }
    
    if ("Variables con Error" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Variables con Error",
        color = "#B91C1C",
        fontWeight = "600",
        whiteSpace = "nowrap"
      )
    }
    
    if ("Nombres" %in% names(df)) {
      dt <- dt %>% formatStyle("Nombres", fontWeight = "600", color = "#0F172A")
    }
    
    dt
  }, server = FALSE)
  
  # ----------------------------------------------------------------------------
  # MODAL DE TENDENCIA HISTÓRICA AL HACER CLIC EN FILA DE ERROR DE DIGITACIÓN
  # ----------------------------------------------------------------------------
  construir_serie_historica_valvula <- function(df_hist, df_actual, modulo_sel, turno_sel, valvula_sel, variedad_sel, labor_tipo) {
    norm_mod_key <- function(x, tur = NA_real_) {
      m0 <- sub("\\.0+$", "", trimws(as.character(x)))
      sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(m0, tur, es_camp_2026 = TRUE))))
    }
    tur_k <- suppressWarnings(as.numeric(turno_sel))
    mod_k <- norm_mod_key(modulo_sel, tur_k)
    val_k <- suppressWarnings(as.numeric(valvula_sel))
    var_k <- toupper(trimws(as.character(variedad_sel)))
    patron_lab <- if (identical(labor_tipo, "flores")) "flores" else "fases"
    
    normalizar_fuente <- function(df_src, origen_tag) {
      if (is.null(df_src) || !is.data.frame(df_src) || nrow(df_src) == 0) return(tibble())
      nms <- names(df_src)
      col_lab <- nms[grepl("^tipo.*eval|^evalua", nms, ignore.case = TRUE) & !grepl("fecha", nms, ignore.case = TRUE)][1]
      if (!is.na(col_lab)) {
        df_src <- df_src[grepl(patron_lab, df_src[[col_lab]], ignore.case = TRUE), , drop = FALSE]
      }
      if (nrow(df_src) == 0) return(tibble())
      
      col_mod <- nms[grepl("^modul", nms, ignore.case = TRUE)][1]
      col_tur <- nms[grepl("^turno", nms, ignore.case = TRUE)][1]
      col_val <- nms[grepl("^valv", nms, ignore.case = TRUE)][1]
      if (is.na(col_mod) || is.na(col_tur) || is.na(col_val)) return(tibble())
      
      tur_vec <- suppressWarnings(as.numeric(df_src[[col_tur]]))
      mod_vec <- norm_mod_key(df_src[[col_mod]], tur_vec)
      val_vec <- suppressWarnings(as.numeric(df_src[[col_val]]))
      
      keep_idx <- which(mod_vec == mod_k & tur_vec == tur_k & val_vec == val_k)
      if (length(keep_idx) == 0) return(tibble())
      sub <- df_src[keep_idx, , drop = FALSE]
      
      col_var <- nms[grepl("^varie", nms, ignore.case = TRUE)][1]
      var_vec <- if (!is.na(col_var)) toupper(trimws(as.character(sub[[col_var]]))) else rep("", nrow(sub))
      if (nzchar(var_k) && any(var_vec == var_k, na.rm = TRUE)) {
        sub <- sub[which(var_vec == var_k), , drop = FALSE]
        var_vec <- var_vec[which(var_vec == var_k)]
      }
      if (nrow(sub) == 0) return(tibble())
      
      col_fec <- if ("Fecha" %in% nms) "Fecha" else if ("Fecha de Evaluación" %in% nms) "Fecha de Evaluación" else nms[grepl("^fecha", nms, ignore.case = TRUE)][1]
      col_sem <- if ("Semana_Num" %in% nms) "Semana_Num" else if ("Semana" %in% nms) "Semana" else NA_character_
      col_pto <- nms[grepl("^punto", nms, ignore.case = TRUE)][1]
      col_nom <- nms[grepl("^nom", nms, ignore.case = TRUE)][1]
      
      get_num_col <- function(pattern) {
        cn <- nms[grepl(pattern, nms, ignore.case = TRUE)][1]
        if (is.na(cn)) return(rep(0, nrow(sub)))
        v <- suppressWarnings(as.numeric(sub[[cn]]))
        v[is.na(v)] <- 0
        v
      }
      
      fec_d <- if (!is.na(col_fec)) extraer_solo_fecha(sub[[col_fec]]) else rep(as.Date(NA), nrow(sub))
      sem_n <- if (!is.na(col_sem)) {
        suppressWarnings(as.integer(gsub("\\D+", "", as.character(sub[[col_sem]]))))
      } else {
        suppressWarnings(as.integer(lubridate::isoweek(fec_d)))
      }
      sem_n <- ifelse(is.na(sem_n) & !is.na(fec_d), as.integer(lubridate::isoweek(fec_d)), sem_n)
      
      pto_i <- if (!is.na(col_pto)) suppressWarnings(as.integer(sub[[col_pto]])) else rep(1L, nrow(sub))
      nom_c <- if (!is.na(col_nom)) trimws(as.character(sub[[col_nom]])) else rep("", nrow(sub))
      
      v_bot   <- get_num_col("boton")
      v_flo   <- get_num_col("^flor(es)?$")
      v_bpeq  <- get_num_col("peque")
      v_bgra  <- get_num_col("grande|verde")
      v_f1    <- get_num_col("fase.*1|fase1")
      v_f2    <- get_num_col("fase.*2|fase2")
      v_bcrem <- get_num_col("crema")
      v_bmad  <- get_num_col("madur")
      v_bcos  <- get_num_col("cosech")
      v_yem   <- get_num_col("yema")
      v_pl_pr <- get_num_col("^plantas?\\s+prod")
      v_pl_no <- get_num_col("plantas?.*no.*prod")
      v_pl_tt <- get_num_col("^total.*planta")
      v_tot_pl <- ifelse(v_pl_tt > 0, v_pl_tt, v_pl_pr + v_pl_no)
      v_mues  <- extraer_muestra_bd(sub, tipo_eval = if (identical(labor_tipo, "flores")) "Flores" else "Fases")
      
      # Fórmula oficial ACP:
      # - Flores: Botones Florales + Flores
      # - Fases:  Botones + Flores + Bayas Pequeñas + Bayas Grandes Verdes + Fase 1 + Fase 2 + Bayas Cremas + Bayas Maduras
      v_tot_calc <- if (identical(labor_tipo, "flores")) {
        v_bot + v_flo
      } else {
        v_bot + v_flo + v_bpeq + v_bgra + v_f1 + v_f2 + v_bcrem + v_bmad
      }
      v_tot <- v_tot_calc
      v_org_pl <- ifelse(!is.na(v_mues) & v_mues > 0, round(v_tot_calc / v_mues, 2), round(v_tot_calc, 1))
      
      anio_n <- if ("Año" %in% nms) {
        suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(sub[["Año"]]))))
      } else {
        rep(NA_integer_, nrow(sub))
      }
      anio_n <- ifelse(is.na(anio_n) & !is.na(fec_d), as.integer(lubridate::isoyear(fec_d)), anio_n)
      anio_n <- ifelse(is.na(anio_n), as.integer(format(Sys.Date(), "%Y")), anio_n)
      
      tibble(
        Origen               = origen_tag,
        Anio_Num             = anio_n,
        Fecha_Date           = fec_d,
        Semana_Num           = sem_n,
        Punto                = pto_i,
        Nombres              = nom_c,
        Variedad             = var_vec,
        `Botones Florales`   = v_bot,
        Flores               = v_flo,
        `Bayas Pequeñas`     = v_bpeq,
        `Bayas Grandes Verdes` = v_bgra,
        `Fase 1`             = v_f1,
        `Fase 2`             = v_f2,
        `Bayas Cremas`       = v_bcrem,
        `Bayas Maduras`      = v_bmad,
        `Bayas Cosechables`  = v_bcos,
        `Yemas Hinchadas`    = v_yem,
        Total_Plantas        = round(v_tot_pl, 0),
        Muestra              = v_mues,
        Total_Organos        = round(v_tot, 1),
        Organos_Planta       = v_org_pl
      ) %>%
        filter(!is.na(Semana_Num) | !is.na(Fecha_Date))
    }
    
    df_h <- normalizar_fuente(df_hist, "hist")
    df_a <- normalizar_fuente(df_actual, "actual")
    df_all <- bind_rows(df_a, df_h)
    if (nrow(df_all) == 0) return(tibble())
    
    # Deduplicar por (Anio_Num, Semana_Num, Punto) priorizando el dato actual recién subido
    df_all %>%
      mutate(
        .ord_orig = ifelse(Origen == "actual", 1L, 2L)
      ) %>%
      arrange(.ord_orig, desc(Fecha_Date)) %>%
      distinct(Anio_Num, Semana_Num, Punto, .keep_all = TRUE) %>%
      select(-.ord_orig) %>%
      arrange(Anio_Num, Semana_Num, Fecha_Date, Punto) %>%
      mutate(
        Etiqueta_X = ifelse(
          !is.na(Semana_Num),
          paste0("S", Semana_Num),
          format(Fecha_Date, "%d/%m")
        )
      )
  }
  
  # 2B. Pestaña: Mala Evaluación (Agrupado de todos los puntos por Módulo-Turno-Válvula vs Histórico)
  output$tabla_audit_mala_eval <- renderDT({
    is_flores <- (rv_audit$labor == "flores")
    df <- if (is_flores) datos_flores_mala_eval_display() else datos_fases_mala_eval_display()
    req(df)
    
    dt <- datatable(
      df,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en mala evaluación:",
          searchPlaceholder = "Filtrar por válvula, evaluador u observación...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ válvulas con mala evaluación (clic en observación para ver gráfico)",
          infoEmpty = "Sin alertas de mala evaluación",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
    
    if ("Severidad" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Severidad",
        backgroundColor = styleEqual(c("Alta (Error)", "Media"), c("#FEE2E2", "#FEF3C7")),
        color = styleEqual(c("Alta (Error)", "Media"), c("#991B1B", "#92400E")),
        fontWeight = "700"
      )
    }
    
    if ("Observación" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Observación",
        color = "#B45309",
        fontWeight = "600",
        cursor = "pointer"
      )
    }
    
    if ("Δ Máx (%)" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Δ Máx (%)",
        fontWeight = "700",
        color = styleInterval(c(50), c("#B45309", "#DC2626"))
      )
    }
    
    if ("Prom. Actual" %in% names(df)) {
      dt <- dt %>% formatStyle("Prom. Actual", fontWeight = "700", color = "#0F172A")
    }
    
    if ("Nombres" %in% names(df)) {
      dt <- dt %>% formatStyle("Nombres", fontWeight = "600", color = "#0F172A")
    }
    
    dt
  }, server = FALSE)
  
  # ----------------------------------------------------------------------------
  # MOTOR DE EDICIÓN REACTIVA DE ERRORES & SINCRONIZACIÓN CON TABLA DATOS + REGISTRO DE ERRORES ORIGINALES
  # ----------------------------------------------------------------------------
  obtener_filas_bd_valvula <- function(df_bd, modulo = NULL, turno = NULL, valvula = NULL, variedad = NULL, labor_tipo = "flores",
                                       sem_num = NULL, fecha_d = NULL, punto_sel = NULL, dni_sel = NULL,
                                       solo_fila_exacta = FALSE,
                                       modulo_sel = NULL, turno_sel = NULL, valvula_sel = NULL, variedad_sel = NULL) {
    if (is.null(modulo))   modulo   <- modulo_sel
    if (is.null(turno))    turno    <- turno_sel
    if (is.null(valvula))  valvula  <- valvula_sel
    if (is.null(variedad)) variedad <- variedad_sel
    if (is.null(df_bd) || !is.data.frame(df_bd) || nrow(df_bd) == 0) return(tibble())
    if (is.null(modulo) || is.null(turno) || is.null(valvula)) return(tibble())
    norm_mod <- function(x, tur = NA_real_) {
      m0 <- sub("\\.0+$", "", trimws(as.character(x)))
      sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(m0, tur, es_camp_2026 = TRUE))))
    }
    tur_k <- suppressWarnings(as.numeric(turno))
    mod_k <- norm_mod(modulo, tur_k)
    val_k <- suppressWarnings(as.numeric(valvula))
    patron_lab <- if (identical(labor_tipo, "flores")) "flores" else "fases"
    
    nms <- names(df_bd)
    col_lab <- nms[grepl("^tipo.*eval|^evalua", nms, ignore.case = TRUE) & !grepl("fecha", nms, ignore.case = TRUE)][1]
    col_mod <- nms[grepl("^modul", nms, ignore.case = TRUE)][1]
    col_tur <- nms[grepl("^turno", nms, ignore.case = TRUE)][1]
    col_val <- nms[grepl("^valv", nms, ignore.case = TRUE)][1]
    col_fec <- if ("Fecha" %in% nms) "Fecha" else if ("Fecha de Evaluación" %in% nms) "Fecha de Evaluación" else nms[grepl("^fecha", nms, ignore.case = TRUE)][1]
    col_pto <- nms[grepl("^punto", nms, ignore.case = TRUE)][1]
    col_dni <- nms[grepl("^dni", nms, ignore.case = TRUE)][1]
    
    f_vec   <- if (!is.na(col_fec)) extraer_solo_fecha(df_bd[[col_fec]]) else rep(as.Date(NA), nrow(df_bd))
    sem_vec <- if ("Semana" %in% nms) suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(df_bd$Semana)))) else as.integer(lubridate::isoweek(f_vec))
    sem_vec <- ifelse(is.na(sem_vec) & !is.na(f_vec), as.integer(lubridate::isoweek(f_vec)), sem_vec)
    
    tur_bd <- suppressWarnings(as.numeric(df_bd[[col_tur]]))
    es_lab <- if (!is.na(col_lab)) grepl(patron_lab, df_bd[[col_lab]], ignore.case = TRUE) else rep(TRUE, nrow(df_bd))
    es_mtv <- (norm_mod(df_bd[[col_mod]], tur_bd) == mod_k) &
              (tur_bd == tur_k) &
              (suppressWarnings(as.numeric(df_bd[[col_val]])) == val_k)
    
    keep <- which(es_lab & es_mtv)
    if (length(keep) == 0) return(tibble())
    
    col_var <- if ("VARIEDAD" %in% nms) "VARIEDAD" else if ("Variedad" %in% nms) "Variedad" else NA_character_
    if (!is.null(variedad) && nzchar(trimws(as.character(variedad))) && !is.na(col_var) && length(keep) > 1) {
      var_t <- toupper(trimws(as.character(variedad)))
      keep_v <- keep[which(toupper(trimws(as.character(df_bd[[col_var]][keep]))) == var_t)]
      if (length(keep_v) > 0) keep <- keep_v
    }
    
    if (!is.null(sem_num) && !is.na(sem_num)) {
      keep_sem <- keep[which(sem_vec[keep] == as.integer(sem_num))]
      if (length(keep_sem) > 0) keep <- keep_sem
    } else if (!is.null(fecha_d) && !is.na(fecha_d)) {
      sem_f <- as.integer(lubridate::isoweek(fecha_d))
      keep_sem <- keep[which(sem_vec[keep] == sem_f)]
      if (length(keep_sem) > 0) keep <- keep_sem
    }
    
    if (isTRUE(solo_fila_exacta)) {
      if (!is.null(fecha_d) && !is.na(fecha_d)) {
        keep_f <- keep[which(f_vec[keep] == fecha_d)]
        if (length(keep_f) > 0) keep <- keep_f
      }
      if (!is.null(punto_sel) && !is.na(punto_sel) && !is.na(col_pto)) {
        keep_p <- keep[which(suppressWarnings(as.integer(df_bd[[col_pto]][keep])) == as.integer(punto_sel))]
        if (length(keep_p) > 0) keep <- keep_p
      }
      if (!is.null(dni_sel) && nzchar(as.character(dni_sel)) && !is.na(col_dni)) {
        d_target <- as.character(as.integer(suppressWarnings(as.numeric(dni_sel))))
        d_vec <- as.character(as.integer(suppressWarnings(as.numeric(df_bd[[col_dni]][keep]))))
        keep_d <- keep[which(d_vec == d_target)]
        if (length(keep_d) > 0) keep <- keep_d
      }
      keep <- keep[1]
    }
    
    sub <- df_bd[keep, , drop = FALSE]
    if (!is.na(col_pto) && nrow(sub) > 1) {
      ptos <- suppressWarnings(as.integer(sub[[col_pto]]))
      if (!is.null(punto_sel) && !is.na(punto_sel)) {
        ord <- order(ifelse(ptos == as.integer(punto_sel), 0L, 1L), ptos)
      } else {
        ord <- order(ptos)
      }
      sub <- sub[ord, , drop = FALSE]
    }
    sub
  }

  construir_panel_edicion_modal <- function(filas_bd, is_flores, categoria_err, obs_choices, obs_default,
                                            permitir_editar_ubicacion = FALSE, permitir_eliminar = FALSE) {
    if (is.null(filas_bd) || !is.data.frame(filas_bd) || nrow(filas_bd) == 0) return(NULL)
    
    cols_organos <- if (is_flores) {
      c("Botones Florales", "Flores", "Yemas Hinchadas", "Muestra")
    } else {
      c("Bayas Pequeñas", "Bayas Grandes Verdes", "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras",
        "Bayas Cosechables", "Plantas Productivas", "Plantas No Productivas", "Muestra")
    }
    
    # Catálogo completo de variedades disponibles (programación + mapa de campo)
    vars_prog <- if (!is.null(rv_prog$data) && "Variedad" %in% names(rv_prog$data)) toupper(trimws(as.character(rv_prog$data$Variedad))) else character(0)
    vars_mapa <- if (exists("df_valvulas_mapa_conteo") && !is.null(df_valvulas_mapa_conteo) && "Variedad" %in% names(df_valvulas_mapa_conteo)) toupper(trimws(as.character(df_valvulas_mapa_conteo$Variedad))) else character(0)
    vars_cat  <- sort(unique(na.omit(c(vars_prog, vars_mapa))))
    vars_cat  <- vars_cat[nzchar(vars_cat)]
    
    cards_puntos <- lapply(seq_len(nrow(filas_bd)), function(k) {
      r <- filas_bd[k, , drop = FALSE]
      pto_v <- if ("Punto" %in% names(r)) suppressWarnings(as.integer(r$Punto[1])) else k
      fec_d <- extraer_solo_fecha(if ("Fecha" %in% names(r)) r$Fecha[1] else r[[1]][1])
      fec_s <- if (!is.na(fec_d)) format(fec_d, "%Y-%m-%d") else ""
      nom_s <- if ("Nombres" %in% names(r)) as.character(r$Nombres[1]) else "-"
      dni_s <- if ("DNI" %in% names(r)) as.character(as.integer(suppressWarnings(as.numeric(r$DNI[1])))) else ""
      mod_s <- if ("Modulo" %in% names(r)) as.character(r$Modulo[1]) else ""
      tur_s <- if ("Turno" %in% names(r)) suppressWarnings(as.numeric(r$Turno[1])) else 1
      val_s <- if ("Valvula" %in% names(r)) suppressWarnings(as.numeric(r$Valvula[1])) else 1
      var_s <- if ("VARIEDAD" %in% names(r)) toupper(trimws(as.character(r$VARIEDAD[1]))) else if ("Variedad" %in% names(r)) toupper(trimws(as.character(r$Variedad[1]))) else ""
      lab_s <- if ("Tipo de Evaluación" %in% names(r)) trimws(as.character(r$`Tipo de Evaluación`[1])) else if (is_flores) "Conteo de Flores" else "Conteo de Fases"
      var_choices <- unique(c(if (nzchar(var_s)) var_s else NULL, vars_cat))
      tot_s  <- round(calcular_total_organos_bd(r, tipo_eval = if (is_flores) "Flores" else "Fases")[1], 1)
      mues_s <- extraer_muestra_bd(r, tipo_eval = if (is_flores) "Flores" else "Fases")[1]
      pl_s   <- if (!is.na(mues_s) && mues_s > 0) round(tot_s / mues_s, 1) else NA_real_
      obs_s <- if ("Observación" %in% names(r) && !is.na(r$Observación[1]) && nzchar(trimws(as.character(r$Observación[1]))) && as.character(r$Observación[1]) != "NA") {
        trimws(as.character(r$Observación[1]))
      } else ""
      
      ubicacion_inputs <- tags$div(
        class = "ek-edit-organos-grid",
        style = "margin-bottom: 8px; padding-bottom: 8px; border-bottom: 1px dashed var(--border-subtle);",
        tags$div(
          class = "ek-edit-field",
          tags$label(class = "ek-edit-lbl", "Fecha (YYYY-MM-DD)"),
          textInput(paste0("edit_pt_", k, "_fecha"), label = NULL, value = fec_s, width = "100%")
        ),
        tags$div(
          class = "ek-edit-field",
          tags$label(class = "ek-edit-lbl", "Módulo"),
          textInput(paste0("edit_pt_", k, "_modulo"), label = NULL, value = mod_s, width = "100%")
        ),
        tags$div(
          class = "ek-edit-field",
          tags$label(class = "ek-edit-lbl", "Turno"),
          numericInput(paste0("edit_pt_", k, "_turno"), label = NULL, value = tur_s, min = 1, step = 1, width = "100%")
        ),
        tags$div(
          class = "ek-edit-field",
          tags$label(class = "ek-edit-lbl", "Válvula"),
          numericInput(paste0("edit_pt_", k, "_valvula"), label = NULL, value = val_s, min = 1, step = 1, width = "100%")
        ),
        tags$div(
          class = "ek-edit-field",
          tags$label(class = "ek-edit-lbl", "Variedad"),
          selectInput(paste0("edit_pt_", k, "_variedad"), label = NULL, choices = var_choices, selected = var_s, selectize = FALSE, width = "100%")
        ),
        tags$div(
          class = "ek-edit-field",
          tags$label(class = "ek-edit-lbl", "Punto"),
          numericInput(paste0("edit_pt_", k, "_punto"), label = NULL, value = pto_v, min = 1, max = 10, step = 1, width = "100%")
        ),
        tags$div(
          class = "ek-edit-field",
          tags$label(class = "ek-edit-lbl", "Evaluación"),
          selectInput(paste0("edit_pt_", k, "_labor"), label = NULL, choices = c("Conteo de Flores", "Conteo de Fases"), selected = lab_s, selectize = FALSE, width = "100%")
        ),
        tags$div(
          class = "ek-edit-field",
          tags$label(class = "ek-edit-lbl", "DNI Evaluador"),
          textInput(paste0("edit_pt_", k, "_dni"), label = NULL, value = dni_s, width = "100%")
        )
      )
      
      organos_inputs <- tags$div(
        class = "ek-edit-organos-grid",
        lapply(seq_along(cols_organos), function(j) {
          cn <- cols_organos[j]
          val_actual <- if (cn %in% names(r)) suppressWarnings(as.numeric(r[[cn]][1])) else 0
          if (is.na(val_actual)) val_actual <- 0
          tags$div(
            class = "ek-edit-field",
            tags$label(class = "ek-edit-lbl", cn),
            numericInput(paste0("edit_pt_", k, "_org_", j), label = NULL, value = val_actual, min = 0, step = 1, width = "100%")
          )
        })
      )
      
      tags$div(
        class = paste0("ek-edit-point-card", if (k == 1) " is-primary-point" else ""),
        tags$div(
          class = "ek-edit-point-header",
          tags$div(
            class = "ek-edit-point-title",
            tags$span(class = paste0("dig-pto-chip pto-", pto_v), paste0("Punto ", pto_v)),
            tags$span(sprintf("Fecha: %s · Evaluador: %s (DNI: %s)", ifelse(nzchar(fec_s), fec_s, "-"), nom_s, dni_s))
          ),
          tags$div(
            class = "ek-edit-point-meta",
            if (nzchar(obs_s)) tags$span(class = "ek-edit-obs-badge", obs_s),
            tags$span(
              class = "ek-edit-tot-badge",
              if (!is.na(pl_s)) {
                sprintf("Total: %s órg. · %.1f /pl. (M=%s)", format(tot_s, big.mark = ","), pl_s, format(mues_s, big.mark = ","))
              } else {
                sprintf("Total actual: %s órg.", format(tot_s, big.mark = ","))
              }
            ),
            if (isTRUE(permitir_eliminar) && nrow(filas_bd) > 1) {
              tags$button(
                type = "button",
                class = "btn btn-xs btn-default ek-btn-delete-row",
                style = "height: 24px; padding: 0 8px; font-size: 11px; margin-left: 6px;",
                onclick = sprintf("Shiny.setInputValue('btn_del_pt_idx', %d, {priority: 'event'});", k),
                "Eliminar este punto"
              )
            }
          )
        ),
        ubicacion_inputs,
        organos_inputs
      )
    })
    
    tags$div(
      class = "ek-edit-modal-panel",
      tags$div(
        class = "ek-edit-panel-toolbar",
        tags$div(
          tags$div(class = "ek-edit-panel-title", "Editar valores y actualizar tabla Datos"),
          tags$div(class = "ek-edit-panel-sub", "Al guardar se actualiza la data principal, se recalcula en todos los tipos de errores y se conserva el error original en el historial del evaluador.")
        ),
        tags$span(class = "dig-modal-chart-badge", sprintf("%d registro(s) cargado(s)", nrow(filas_bd)))
      ),
      tags$div(class = "ek-edit-points-list", cards_puntos),
      tags$div(
        class = "ek-edit-panel-footer",
        tags$div(
          class = "ek-edit-obs-select-wrap",
          tags$label(class = "ek-edit-lbl", "Observación a registrar en tabla Datos"),
          selectInput("edit_modal_observacion", label = NULL, choices = obs_choices, selected = obs_default, width = "100%")
        ),
        tags$div(
          class = "ek-edit-actions-wrap",
          if (isTRUE(permitir_eliminar)) {
            actionButton("btn_eliminar_fila_error", "Eliminar registro de Datos", class = "btn btn-default ek-btn-delete-row")
          },
          actionButton("btn_guardar_edicion_error", "Guardar corrección en Datos", class = "btn btn-success ek-btn-save-row")
        )
      )
    )
  }

  # Reemplazar o eliminar filas en un dataframe BD de 34 columnas
  actualizar_filas_en_tabla_bd <- function(df_target, filas_orig, filas_nuevas = NULL, eliminar = FALSE) {
    if (is.null(df_target) || !is.data.frame(df_target) || nrow(df_target) == 0) return(df_target)
    if (is.null(filas_orig) || !is.data.frame(filas_orig) || nrow(filas_orig) == 0) return(df_target)
    
    firma_estricta <- function(d) {
      f_s   <- as.character(extraer_solo_fecha(if ("Fecha" %in% names(d)) d$Fecha else d[[1]]))
      tur_n <- if ("Turno" %in% names(d)) suppressWarnings(as.numeric(d$Turno)) else rep(1, nrow(d))
      mod_s <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(d$Modulo, tur_n, es_camp_2026 = TRUE))))
      tur_s <- as.character(tur_n)
      val_s <- as.character(suppressWarnings(as.numeric(d$Valvula)))
      var_s <- if ("VARIEDAD" %in% names(d)) toupper(trimws(as.character(d$VARIEDAD))) else if ("Variedad" %in% names(d)) toupper(trimws(as.character(d$Variedad))) else rep("", nrow(d))
      pto_s <- as.character(suppressWarnings(as.integer(d$Punto)))
      lab_s <- ifelse(grepl("fases", as.character(if ("Tipo de Evaluación" %in% names(d)) d$`Tipo de Evaluación` else d$Evaluación), ignore.case = TRUE), "FASES", "FLORES")
      dni_s <- sub("^0+", "", sub("\\.0+$", "", trimws(as.character(d$DNI))))
      tot_s <- as.character(round(calcular_total_organos_bd(d), 1))
      paste(f_s, mod_s, tur_s, val_s, var_s, pto_s, lab_s, dni_s, tot_s, sep = "||")
    }
    
    firma_clave_dni <- function(d) {
      dni_s <- sub("^0+", "", sub("\\.0+$", "", trimws(as.character(d$DNI))))
      paste(generar_clave_conteo_bd(d), dni_s, sep = "___")
    }
    
    firma_clave <- function(d) {
      generar_clave_conteo_bd(d)
    }
    
    sigs_target     <- firma_estricta(df_target)
    keys_dni_target <- firma_clave_dni(df_target)
    keys_target     <- firma_clave(df_target)
    sigs_orig       <- firma_estricta(filas_orig)
    keys_dni_orig   <- firma_clave_dni(filas_orig)
    keys_orig       <- firma_clave(filas_orig)
    
    usados <- integer(0)
    idxs_match <- integer(nrow(filas_orig))
    
    for (i in seq_len(nrow(filas_orig))) {
      cand <- setdiff(which(sigs_target == sigs_orig[i]), usados)
      if (length(cand) == 0) {
        cand <- setdiff(which(keys_dni_target == keys_dni_orig[i]), usados)
      }
      if (length(cand) == 0) {
        cand <- setdiff(which(keys_target == keys_orig[i]), usados)
      }
      if (length(cand) > 0) {
        idxs_match[i] <- cand[1]
        usados <- c(usados, cand[1])
      } else {
        idxs_match[i] <- NA_integer_
      }
    }
    
    valid_m <- which(!is.na(idxs_match))
    if (length(valid_m) == 0) return(df_target)
    
    if (isTRUE(eliminar)) {
      df_target <- df_target[-idxs_match[valid_m], , drop = FALSE]
    } else if (!is.null(filas_nuevas) && nrow(filas_nuevas) == nrow(filas_orig)) {
      filas_aligned <- alinear_esquema_bd(filas_nuevas, df_target)
      for (i in valid_m) {
        df_target[idxs_match[i], ] <- filas_aligned[i, , drop = FALSE]
      }
    }
    df_target
  }

  aplicar_edicion_bd_conteo <- function(filas_orig, filas_nuevas = NULL, eliminar = FALSE,
                                        categoria_error = "Error de Digitación",
                                        detalle_error = "", observacion_txt = "Actualizado por error de digitación") {
    req(!is.null(filas_orig), nrow(filas_orig) > 0)
    ahora_txt <- format(lubridate::now(tzone = "America/Lima"), "%Y-%m-%d %H:%M:%S")
    is_flores <- identical(rv_dig_modal$labor, "flores")
    lab_full  <- if (is_flores) "Conteo de Flores" else "Conteo de Fases"
    
    # 1. Determinar qué filas cambiaron realmente (o aplicar a la 1ra fila si solo se guardó observación)
    if (!isTRUE(eliminar) && !is.null(filas_nuevas)) {
      filas_nuevas <- recalcular_campos_derivados_bd(filas_nuevas)
      cambio_fila <- logical(nrow(filas_orig))
      for (i in seq_len(nrow(filas_orig))) {
        res_o <- resumir_valores_organos_fila(filas_orig[i, , drop = FALSE], es_flores = is_flores)
        res_n <- resumir_valores_organos_fila(filas_nuevas[i, , drop = FALSE], es_flores = is_flores)
        misma_ub <- identical(as.character(extraer_solo_fecha(filas_orig$Fecha[i])), as.character(extraer_solo_fecha(filas_nuevas$Fecha[i]))) &&
                    identical(as.character(filas_orig$Modulo[i]), as.character(filas_nuevas$Modulo[i])) &&
                    identical(as.numeric(filas_orig$Turno[i]), as.numeric(filas_nuevas$Turno[i])) &&
                    identical(as.numeric(filas_orig$Valvula[i]), as.numeric(filas_nuevas$Valvula[i])) &&
                    identical(toupper(trimws(as.character(filas_orig$VARIEDAD[i]))), toupper(trimws(as.character(filas_nuevas$VARIEDAD[i])))) &&
                    identical(as.integer(filas_orig$Punto[i]), as.integer(filas_nuevas$Punto[i])) &&
                    identical(as.character(filas_orig$`Tipo de Evaluación`[i]), as.character(filas_nuevas$`Tipo de Evaluación`[i])) &&
                    identical(as.character(filas_orig$DNI[i]), as.character(filas_nuevas$DNI[i]))
        cambio_fila[i] <- (!identical(res_o, res_n)) || (!misma_ub)
      }
      if (!any(cambio_fila)) cambio_fila[1] <- TRUE
      
      if (!("Observación" %in% names(filas_nuevas))) filas_nuevas$`Observación` <- ""
      for (i in which(cambio_fila)) {
        filas_nuevas$`Observación`[i] <- observacion_txt
      }
    } else {
      cambio_fila <- rep(TRUE, nrow(filas_orig))
    }
    
    # 2. Registrar error original y valores antes/después en el Registro de Errores Originales
    idx_afectadas <- which(cambio_fila)
    entries_reg <- lapply(idx_afectadas, function(i) {
      ro <- filas_orig[i, , drop = FALSE]
      rn <- if (!isTRUE(eliminar) && !is.null(filas_nuevas)) filas_nuevas[i, , drop = FALSE] else NULL
      f_d <- extraer_solo_fecha(ro$Fecha[1])
      sem_n <- if ("Semana" %in% names(ro)) suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(ro$Semana[1])))) else as.integer(lubridate::isoweek(f_d))
      if (is.na(sem_n) && !is.na(f_d)) sem_n <- as.integer(lubridate::isoweek(f_d))
      dni_c <- as.character(as.integer(suppressWarnings(as.numeric(ro$DNI[1]))))
      pto_i <- suppressWarnings(as.integer(ro$Punto[1]))
      pto_key <- if (identical(categoria_error, "Mala Evaluación")) NA_integer_ else pto_i
      
      tibble(
        ID_Error               = generar_id_error_unico(sem_n, ro$Modulo[1], ro$Turno[1], ro$Valvula[1], pto_key, lab_full, dni_c, categoria_error),
        Fecha_Hora_Registro    = ahora_txt,
        Semana_Num             = sem_n,
        Semana                 = paste0("Sem ", sem_n),
        Fecha                  = ifelse(!is.na(f_d), format(f_d, "%Y-%m-%d"), as.character(ro$Fecha[1])),
        DNI                    = ifelse(is.na(dni_c), as.character(ro$DNI[1]), dni_c),
        Nombres                = as.character(ro$Nombres[1]),
        Modulo                 = as.character(ro$Modulo[1]),
        Turno                  = suppressWarnings(as.numeric(ro$Turno[1])),
        Valvula                = suppressWarnings(as.numeric(ro$Valvula[1])),
        VARIEDAD               = as.character(ro$VARIEDAD[1]),
        Punto                  = pto_i,
        Labor                  = lab_full,
        Categoria_Error        = categoria_error,
        Severidad              = "Corregido",
        Detalle_Error_Original = ifelse(nzchar(detalle_error), detalle_error, categoria_error),
        Valores_Originales     = resumir_valores_organos_fila(ro, es_flores = is_flores),
        Valores_Corregidos     = if (isTRUE(eliminar)) "Registro eliminado en auditoría" else resumir_valores_organos_fila(rn, es_flores = is_flores),
        Observacion_Datos      = if (isTRUE(eliminar)) "Eliminado" else observacion_txt,
        Estado_Error           = "Corregido en auditoría"
      )
    })
    es_fase2_ed <- identical(rv$vista_activa, "auditoria_detallada")
    df_entries <- bind_rows(entries_reg)
    if (nrow(df_entries) > 0) {
      # En Fase 1 (pre-consolidación), acumular errores corregidos en memoria y persistir en disco solo al confirmar "Consolidar ->"
      rv_errores_originales(registrar_lote_errores_originales(
        rv_errores_originales(), df_entries, es_correccion = TRUE, guardar_disco = es_fase2_ed
      ))
    }
    
    # 3. Actualizar fuentes reactivas de Datos:
    #    - Si la fila pertenece al archivo subido en Fase 1 (rv$bd_lote_activo), actualizar SOLO el lote en memoria
    #      sin modificar el RDS espejo en disco hasta que el usuario confirme "Consolidar ->".
    #    - Si estamos en Fase 2 o editando un registro del histórico RDS (sin coincidencia en el lote), actualizar el RDS espejo.
    actualizo_lote <- FALSE
    if (!is.null(rv$bd_lote_activo) && nrow(rv$bd_lote_activo) > 0) {
      n_antes <- nrow(rv$bd_lote_activo)
      bd_lote_upd <- actualizar_filas_en_tabla_bd(rv$bd_lote_activo, filas_orig, filas_nuevas, eliminar = eliminar)
      cambio_lote <- (nrow(bd_lote_upd) != n_antes) || !identical(bd_lote_upd, rv$bd_lote_activo)
      if (cambio_lote) {
        rv$bd_lote_activo <- bd_lote_upd
        rv$processed_data <- normalizar_conteo_bd(rv$bd_lote_activo)
        actualizo_lote <- TRUE
      }
    } else if (!is.null(rv$raw_data) && nrow(rv$raw_data) > 0) {
      bd_init <- mapear_reporte_a_bd_acp(rv$raw_data)
      bd_lote_upd <- actualizar_filas_en_tabla_bd(bd_init, filas_orig, filas_nuevas, eliminar = eliminar)
      if (!identical(bd_lote_upd, bd_init)) {
        rv$bd_lote_activo <- bd_lote_upd
        rv$processed_data <- normalizar_conteo_bd(rv$bd_lote_activo)
        actualizo_lote <- TRUE
      }
    }
    
    if (!is.null(rv_consolidacion$df_lote_mapped) && nrow(rv_consolidacion$df_lote_mapped) > 0) {
      rv_consolidacion$df_lote_mapped <- actualizar_filas_en_tabla_bd(rv_consolidacion$df_lote_mapped, filas_orig, filas_nuevas, eliminar = eliminar)
      rv_consolidacion$pendiente_excel <- TRUE
      rv_consolidacion$excel_guardado <- FALSE
    } else if (!is.null(rv$bd_lote_activo)) {
      rv_consolidacion$df_lote_mapped <- rv$bd_lote_activo
      rv_consolidacion$pendiente_excel <- TRUE
      rv_consolidacion$excel_guardado <- FALSE
    }
    
    es_fase2 <- identical(rv$vista_activa, "auditoria_detallada")
    if ((es_fase2 || !actualizo_lote) && !is.null(rv_conteo_hist$bd_raw) && nrow(rv_conteo_hist$bd_raw) > 0) {
      bd_hist_upd <- actualizar_filas_en_tabla_bd(rv_conteo_hist$bd_raw, filas_orig, filas_nuevas, eliminar = eliminar)
      if (!identical(bd_hist_upd, rv_conteo_hist$bd_raw)) {
        rv_conteo_hist$bd_raw <- bd_hist_upd
        rv_conteo_hist$data   <- normalizar_conteo_bd(rv_conteo_hist$bd_raw)
        rv_conteo_hist$ultima_sync <- Sys.time()
        if (es_fase2) {
          rv_consolidacion$excel_guardado <- FALSE
          rv_consolidacion$cambios_sin_volcar <- coalesce(rv_consolidacion$cambios_sin_volcar, 0L) + nrow(filas_orig)
        }
        tryCatch(guardar_rds_espejo(rv_conteo_hist$bd_raw, access_token = rv_auth$access_token, subir_drive_api = FALSE), error = function(e) NULL)
      }
    }
  }

  observeEvent(input$btn_guardar_edicion_error, {
    filas_orig <- rv_dig_modal$filas_edicion
    req(!is.null(filas_orig), nrow(filas_orig) > 0)
    is_flores <- identical(rv_dig_modal$labor, "flores")
    
    cols_organos <- if (is_flores) {
      c("Botones Florales", "Flores", "Yemas Hinchadas", "Muestra")
    } else {
      c("Bayas Pequeñas", "Bayas Grandes Verdes", "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras",
        "Bayas Cosechables", "Plantas Productivas", "Plantas No Productivas", "Muestra")
    }
    
    filas_nuevas <- filas_orig
    for (k in seq_len(nrow(filas_orig))) {
      v_pto <- input[[paste0("edit_pt_", k, "_punto")]]
      if (!is.null(v_pto) && !is.na(suppressWarnings(as.numeric(v_pto)))) {
        filas_nuevas$Punto[k] <- suppressWarnings(as.numeric(v_pto))
      }
      v_fec <- input[[paste0("edit_pt_", k, "_fecha")]]
      if (!is.null(v_fec) && nzchar(trimws(as.character(v_fec)))) {
        fd <- extraer_solo_fecha(v_fec)
        if (!is.na(fd)) {
          filas_nuevas$Fecha[k] <- as.POSIXct(as.character(fd), tz = "UTC")
          filas_nuevas$Semana[k] <- paste0("Sem ", lubridate::isoweek(fd))
        }
      }
      v_mod <- input[[paste0("edit_pt_", k, "_modulo")]]
      if (!is.null(v_mod) && nzchar(trimws(as.character(v_mod)))) {
        filas_nuevas$Modulo[k] <- suppressWarnings(as.numeric(trimws(as.character(v_mod))))
      }
      v_tur <- input[[paste0("edit_pt_", k, "_turno")]]
      if (!is.null(v_tur) && !is.na(suppressWarnings(as.numeric(v_tur)))) {
        filas_nuevas$Turno[k] <- suppressWarnings(as.numeric(v_tur))
      }
      v_val <- input[[paste0("edit_pt_", k, "_valvula")]]
      if (!is.null(v_val) && !is.na(suppressWarnings(as.numeric(v_val)))) {
        filas_nuevas$Valvula[k] <- suppressWarnings(as.numeric(v_val))
      }
      v_var <- input[[paste0("edit_pt_", k, "_variedad")]]
      if (!is.null(v_var) && nzchar(trimws(as.character(v_var))) && "VARIEDAD" %in% names(filas_nuevas)) {
        filas_nuevas$VARIEDAD[k] <- toupper(trimws(as.character(v_var)))
      }
      v_lab <- input[[paste0("edit_pt_", k, "_labor")]]
      if (!is.null(v_lab) && nzchar(trimws(as.character(v_lab))) && "Tipo de Evaluación" %in% names(filas_nuevas)) {
        filas_nuevas$`Tipo de Evaluación`[k] <- trimws(as.character(v_lab))
      }
      v_dni <- input[[paste0("edit_pt_", k, "_dni")]]
      if (!is.null(v_dni) && nzchar(trimws(as.character(v_dni)))) {
        d_num <- suppressWarnings(as.numeric(gsub("\\D+", "", as.character(v_dni))))
        if (!is.na(d_num)) {
          dni_prev <- suppressWarnings(as.numeric(filas_nuevas$DNI[k]))
          filas_nuevas$DNI[k] <- d_num
          if (is.na(dni_prev) || dni_prev != d_num) {
            d_str <- as.character(as.integer(d_num))
            nom_nuevo <- NA_character_
            m_dni <- tryCatch(master_dni_universe(), error = function(e) NULL)
            if (!is.null(m_dni) && nrow(m_dni) > 0 && "DNI" %in% names(m_dni)) {
              idx_m <- which(sub("^0+", "", trimws(as.character(m_dni$DNI))) == sub("^0+", "", d_str))[1]
              if (!is.na(idx_m)) {
                col_nm <- intersect(c("Nombres", "Trabajador", "Nombre"), names(m_dni))[1]
                if (!is.na(col_nm)) nom_nuevo <- trimws(as.character(m_dni[[col_nm]][idx_m]))
              }
            }
            if ((is.na(nom_nuevo) || !nzchar(nom_nuevo)) && !is.null(rv_prog$data) && nrow(rv_prog$data) > 0) {
              idx_p <- which(sub("^0+", "", trimws(as.character(rv_prog$data$DNI_o_Codigo))) == sub("^0+", "", d_str))[1]
              if (!is.na(idx_p)) nom_nuevo <- trimws(as.character(rv_prog$data$Trabajador[idx_p]))
            }
            if (!is.na(nom_nuevo) && nzchar(nom_nuevo) && "Nombres" %in% names(filas_nuevas)) {
              filas_nuevas$Nombres[k] <- nom_nuevo
            }
          }
        }
      }
      
      for (j in seq_along(cols_organos)) {
        cn <- cols_organos[j]
        val_in <- input[[paste0("edit_pt_", k, "_org_", j)]]
        if (!is.null(val_in) && cn %in% names(filas_nuevas)) {
          v_num <- suppressWarnings(as.numeric(val_in))
          filas_nuevas[[cn]][k] <- if (!is.na(v_num) && v_num >= 0) v_num else 0
        }
      }
    }
    
    obs_sel <- if (!is.null(input$edit_modal_observacion) && nzchar(input$edit_modal_observacion)) {
      as.character(input$edit_modal_observacion)
    } else "Actualizado por error de digitación"
    
    aplicar_edicion_bd_conteo(
      filas_orig      = filas_orig,
      filas_nuevas    = filas_nuevas,
      eliminar        = FALSE,
      categoria_error = coalesce(rv_dig_modal$categoria_edicion, "Error de Digitación"),
      detalle_error   = coalesce(rv_dig_modal$detalle_error_orig, ""),
      observacion_txt = obs_sel
    )
    
    r1 <- filas_nuevas[1, , drop = FALSE]
    modo_act <- coalesce(rv_dig_modal$modo, "")
    es_fase2_reval <- identical(rv$vista_activa, "auditoria_detallada") && modo_act %in% c("digitacion", "mala_eval")
    
    if (es_fase2_reval) {
      mod_c <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(r1$Modulo[1], suppressWarnings(as.numeric(r1$Turno[1])), es_camp_2026 = TRUE))))
      tur_c <- suppressWarnings(as.numeric(r1$Turno[1]))
      vlv_c <- suppressWarnings(as.numeric(r1$Valvula[1]))
      fec_c <- extraer_solo_fecha(r1$Fecha[1])[1]
      sem_c <- if (!is.na(fec_c)) as.integer(lubridate::isoweek(fec_c)) else suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(r1$Semana[1]))))
      var_c <- if ("VARIEDAD" %in% names(r1)) as.character(r1$VARIEDAD[1]) else ""
      lab_arg <- if (is_flores) "Flores" else "Fases"
      lab_pat <- if (is_flores) "flores" else "fases"
      cat_pat <- if (identical(modo_act, "mala_eval")) "mala evaluaci" else "digitaci|dispersi"
      
      # Re-evaluar automáticamente la válvula contra los umbrales 2026 tras guardar la edición
      df_src_reval <- tryCatch(if (is_flores) datos_flores_raw() else datos_fases_raw(), error = function(e) NULL)
      df_reval <- tryCatch({
        if (is.null(df_src_reval) || nrow(df_src_reval) == 0) {
          tibble()
        } else if (identical(modo_act, "mala_eval")) {
          identificar_mala_evaluacion(df_src_reval, tipo_eval = lab_arg, df_hist = hist_ref_auditoria(), umbral_pct = rv_audit$umbral_mala_eval)
        } else {
          identificar_errores_digitacion(df_src_reval, lab_arg, df_hist = hist_ref_auditoria())
        }
      }, error = function(e) tibble())
      
      sigue_en_error <- FALSE
      raw_valv_reval <- tibble()
      if (!is.null(df_reval) && nrow(df_reval) > 0) {
        f_rv <- extraer_solo_fecha(df_reval$Fecha)
        mod_rv <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(df_reval$Modulo, suppressWarnings(as.numeric(df_reval$Turno)), es_camp_2026 = TRUE))))
        keep_rv <- which(
          mod_rv == mod_c &
          suppressWarnings(as.numeric(df_reval$Turno)) == tur_c &
          suppressWarnings(as.numeric(df_reval$Valvula)) == vlv_c &
          (is.na(fec_c) | (!is.na(f_rv) & f_rv == fec_c))
        )
        if (length(keep_rv) > 0) {
          sigue_en_error <- TRUE
          raw_valv_reval <- df_reval[keep_rv, , drop = FALSE]
        }
      }
      
      if (!sigue_en_error) {
        # La válvula ya cumple los umbrales 2026: limpiar filas hermanas no editadas ("Detectado") del log
        # para que en el historial de errores queden únicamente los puntos efectivamente corregidos.
        reg_cur <- rv_errores_originales()
        if (!is.null(reg_cur) && nrow(reg_cur) > 0) {
          mod_reg <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(reg_cur$Modulo, suppressWarnings(as.numeric(reg_cur$Turno)), es_camp_2026 = TRUE))))
          es_hermana_pend <- (
            suppressWarnings(as.integer(reg_cur$Semana_Num)) == sem_c &
            mod_reg == mod_c &
            suppressWarnings(as.numeric(reg_cur$Turno)) == tur_c &
            suppressWarnings(as.numeric(reg_cur$Valvula)) == vlv_c &
            grepl(lab_pat, as.character(reg_cur$Labor), ignore.case = TRUE) &
            grepl(cat_pat, as.character(reg_cur$Categoria_Error), ignore.case = TRUE) &
            !grepl("Corregido", as.character(reg_cur$Estado_Error), ignore.case = TRUE)
          )
          if (any(es_hermana_pend, na.rm = TRUE)) {
            reg_limpio <- reg_cur[!replace_na(es_hermana_pend, FALSE), , drop = FALSE]
            rv_errores_originales(reg_limpio)
            tryCatch(guardar_registro_errores_rds(reg_limpio), error = function(e) NULL)
          }
        }
        
        session$sendCustomMessage("closeNativeModal", list())
        removeModal()
        session$sendCustomMessage("showSonnerToast", list(
          type        = "success",
          title       = "Corrección guardada · Válvula validada",
          description = sprintf("M%s-T%s-V%s ya cumple los umbrales 2026 y fue retirada de la lista de errores. Quedó registrada como corregida en el historial del evaluador.",
                                mod_c, tur_c, vlv_c)
        ))
      } else {
        # Aún presenta observación: refrescar la serie y resaltados en el modal sin cerrarlo para poder editar otro punto
        rv_dig_modal$serie <- construir_serie_historica_valvula(
          df_hist      = hist_ref_auditoria(),
          df_actual    = datos_bd_completa(),
          modulo_sel   = mod_c,
          turno_sel    = as.character(tur_c),
          valvula_sel  = as.character(vlv_c),
          variedad_sel = var_c,
          labor_tipo   = rv_dig_modal$labor
        )
        rv_dig_modal$filas_edicion <- NULL
        rv_dig_modal$edit_row_key  <- NULL
        rv_dig_modal$edit_row_lbl  <- ""
        if (identical(modo_act, "digitacion") && nrow(raw_valv_reval) > 0) {
          rv_dig_modal$ptos_error_vec <- sort(unique(na.omit(suppressWarnings(as.integer(raw_valv_reval$Punto)))))
          pto_map_new <- list()
          if ("Punto" %in% names(raw_valv_reval) && "Tipo de Inconsistencia" %in% names(raw_valv_reval)) {
            for (ii in seq_len(nrow(raw_valv_reval))) {
              pi_c <- as.character(suppressWarnings(as.integer(raw_valv_reval$Punto[ii])))
              if (!is.na(pi_c) && nzchar(pi_c)) {
                pto_map_new[[pi_c]] <- paste(c(pto_map_new[[pi_c]], as.character(raw_valv_reval$`Tipo de Inconsistencia`[ii])), collapse = " ; ")
              }
            }
          }
          rv_dig_modal$pto_err_map <- pto_map_new
        }
        session$sendCustomMessage("showSonnerToast", list(
          type        = "info",
          title       = "Corrección guardada · Aún con observación",
          description = sprintf("M%s-T%s-V%s fue actualizada, pero aún supera los umbrales 2026. Puedes ajustar otro punto o pulsar 'Validar como correcto'.",
                                mod_c, tur_c, vlv_c)
        ))
      }
    } else {
      session$sendCustomMessage("closeNativeModal", list())
      removeModal()
      
      session$sendCustomMessage("showSonnerToast", list(
        type        = "success",
        title       = "Datos actualizados y error original registrado",
        description = sprintf("M%s-T%s-V%s actualizado en Datos con observación '%s'. El cambio ya se refleja en todas las validaciones.",
                              r1$Modulo[1], r1$Turno[1], r1$Valvula[1], obs_sel)
      ))
    }
  })

  observeEvent(input$btn_del_pt_idx, {
    k_del <- suppressWarnings(as.integer(input$btn_del_pt_idx))
    filas_orig <- rv_dig_modal$filas_edicion
    req(!is.na(k_del), !is.null(filas_orig), nrow(filas_orig) >= k_del, k_del >= 1L)
    rk <- filas_orig[k_del, , drop = FALSE]
    
    aplicar_edicion_bd_conteo(
      filas_orig      = rk,
      filas_nuevas    = NULL,
      eliminar        = TRUE,
      categoria_error = coalesce(rv_dig_modal$categoria_edicion, "Sobrante"),
      detalle_error   = coalesce(rv_dig_modal$detalle_error_orig, "Punto sobrante eliminado"),
      observacion_txt = "Eliminado"
    )
    
    session$sendCustomMessage("closeNativeModal", list())
    removeModal()
    
    session$sendCustomMessage("showSonnerToast", list(
      type        = "info",
      title       = "Punto eliminado y validaciones recalculadas",
      description = sprintf("Se eliminó M%s-T%s-V%s (P%s · %s) de Datos. Faltantes y Sobrantes se reevaluaron automáticamente.",
                            rk$Modulo[1], rk$Turno[1], rk$Valvula[1], rk$Punto[1], rk$Nombres[1])
    ))
  })
  
  observeEvent(input$btn_eliminar_fila_error, {
    filas_orig <- rv_dig_modal$filas_edicion
    req(!is.null(filas_orig), nrow(filas_orig) > 0)
    r1 <- filas_orig[1, , drop = FALSE]
    
    aplicar_edicion_bd_conteo(
      filas_orig      = filas_orig[1, , drop = FALSE],
      filas_nuevas    = NULL,
      eliminar        = TRUE,
      categoria_error = coalesce(rv_dig_modal$categoria_edicion, "Duplicidad"),
      detalle_error   = coalesce(rv_dig_modal$detalle_error_orig, "Registro eliminado"),
      observacion_txt = "Eliminado"
    )
    
    session$sendCustomMessage("closeNativeModal", list())
    removeModal()
    
    session$sendCustomMessage("showSonnerToast", list(
      type        = "info",
      title       = "Registro eliminado de Datos",
      description = sprintf("Se eliminó M%s-T%s-V%s (P%s) de la tabla principal y se registró la incidencia original en el historial del evaluador.",
                            r1$Modulo[1], r1$Turno[1], r1$Valvula[1], r1$Punto[1])
    ))
  })

  # Botón "Validar como correcto" en modales de Fase 2 (Error de Digitación / Mala Evaluación)
  observeEvent(input$btn_validar_como_correcto_modal, {
    fila <- rv_dig_modal$row
    modo <- coalesce(rv_dig_modal$modo, "")
    req(!is.null(fila), nrow(fila) > 0, modo %in% c("digitacion", "mala_eval"))
    if (isTRUE(rv_dig_modal$ya_edito_punto)) {
      session$sendCustomMessage("showSonnerToast", list(
        type        = "info",
        title       = "No disponible tras editar un punto",
        description = "Ya se editó al menos un punto de esta válvula. Guarda la corrección con su observación."
      ))
      return()
    }
    
    is_flores <- identical(rv_dig_modal$labor, "flores")
    es_mala   <- identical(modo, "mala_eval")
    lab_pat   <- if (is_flores) "flores" else "fases"
    tag_val   <- if (es_mala) "Validado correcto (Mala Evaluación)" else "Validado correcto (Digitación)"
    cat_pat   <- if (es_mala) "mala evaluaci" else "digitaci|dispersi"
    
    tur_val <- suppressWarnings(as.numeric(if ("Turno" %in% names(fila)) fila$Turno[1] else NA))
    mod_val <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(
      if ("Modulo" %in% names(fila)) fila$Modulo[1] else "", tur_val, es_camp_2026 = TRUE
    ))))
    vlv_val <- suppressWarnings(as.numeric(if ("Valvula" %in% names(fila)) fila$Valvula[1] else NA))
    fec_val <- extraer_solo_fecha(if ("Fecha" %in% names(fila)) fila$Fecha[1] else NA)[1]
    sem_txt <- if ("Semana" %in% names(fila)) as.character(fila$Semana[1]) else ""
    sem_obs <- suppressWarnings(as.integer(gsub("[^0-9]+", "", sem_txt)))
    if (is.na(sem_obs) && !is.na(fec_val)) sem_obs <- as.integer(lubridate::isoweek(fec_val))
    
    marcar_obs_validado <- function(df_t) {
      if (is.null(df_t) || !is.data.frame(df_t) || nrow(df_t) == 0) return(list(df = df_t, n = 0L))
      col_lab <- intersect(c("Tipo de Evaluación", "Evaluación", "Evaluacion"), names(df_t))[1]
      col_fec <- intersect(c("Fecha", "Fecha de Evaluación"), names(df_t))[1]
      col_obs <- intersect(c("Observación", "Observacion"), names(df_t))[1]
      if (is.na(col_obs)) {
        df_t$`Observación` <- ""
        col_obs <- "Observación"
      }
      tur_t <- suppressWarnings(as.numeric(df_t$Turno))
      mod_t <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(df_t$Modulo, tur_t, es_camp_2026 = TRUE))))
      vlv_t <- suppressWarnings(as.numeric(df_t$Valvula))
      lab_ok <- if (!is.na(col_lab)) grepl(lab_pat, as.character(df_t[[col_lab]]), ignore.case = TRUE) else rep(TRUE, nrow(df_t))
      f_t <- if (!is.na(col_fec)) extraer_solo_fecha(df_t[[col_fec]]) else rep(as.Date(NA), nrow(df_t))
      fec_ok <- if (!is.na(fec_val)) {
        !is.na(f_t) & f_t == fec_val
      } else if (!is.na(sem_obs)) {
        !is.na(f_t) & as.integer(lubridate::isoweek(f_t)) == sem_obs
      } else {
        rep(TRUE, nrow(df_t))
      }
      idxs <- which(mod_t == mod_val & tur_t == tur_val & vlv_t == vlv_val & lab_ok & fec_ok)
      if (length(idxs) == 0) return(list(df = df_t, n = 0L))
      
      obs_cur <- as.character(df_t[[col_obs]][idxs])
      obs_new <- vapply(obs_cur, function(x) {
        x_t <- trimws(coalesce(x, ""))
        if (!nzchar(x_t) || tolower(x_t) == "na") return(tag_val)
        if (grepl(tag_val, x_t, fixed = TRUE)) return(x_t)
        paste0(x_t, " · ", tag_val)
      }, character(1))
      df_t[[col_obs]][idxs] <- obs_new
      list(df = df_t, n = length(idxs))
    }
    
    n_marcadas <- 0L
    if (!is.null(rv_conteo_hist$bd_raw) && nrow(rv_conteo_hist$bd_raw) > 0) {
      res_h <- marcar_obs_validado(rv_conteo_hist$bd_raw)
      if (res_h$n > 0L) {
        rv_conteo_hist$bd_raw <- res_h$df
        rv_conteo_hist$data   <- normalizar_conteo_bd(rv_conteo_hist$bd_raw)
        rv_conteo_hist$ultima_sync <- Sys.time()
        rv_consolidacion$excel_guardado <- FALSE
        rv_consolidacion$cambios_sin_volcar <- coalesce(rv_consolidacion$cambios_sin_volcar, 0L) + res_h$n
        tryCatch(guardar_rds_espejo(rv_conteo_hist$bd_raw, access_token = rv_auth$access_token, subir_drive_api = FALSE), error = function(e) NULL)
        n_marcadas <- n_marcadas + res_h$n
      }
    }
    if (!is.null(rv$bd_lote_activo) && nrow(rv$bd_lote_activo) > 0) {
      res_l <- marcar_obs_validado(rv$bd_lote_activo)
      if (res_l$n > 0L) {
        rv$bd_lote_activo <- res_l$df
        rv$processed_data <- normalizar_conteo_bd(rv$bd_lote_activo)
        n_marcadas <- max(n_marcadas, res_l$n)
      }
    }
    if (!is.null(rv_consolidacion$df_lote_mapped) && nrow(rv_consolidacion$df_lote_mapped) > 0) {
      res_m <- marcar_obs_validado(rv_consolidacion$df_lote_mapped)
      if (res_m$n > 0L) rv_consolidacion$df_lote_mapped <- res_m$df
    }
    
    # Retirar del log de errores (rv_errores_originales) los registros NO corregidos de esta válvula/categoría
    # para que NO contabilice como error del evaluador ni aparezca en Resumen de Errores.
    reg_cur <- rv_errores_originales()
    if (!is.null(reg_cur) && nrow(reg_cur) > 0) {
      mod_reg <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(reg_cur$Modulo, suppressWarnings(as.numeric(reg_cur$Turno)), es_camp_2026 = TRUE))))
      sem_ok <- if (!is.na(sem_obs)) suppressWarnings(as.integer(reg_cur$Semana_Num)) == sem_obs else rep(TRUE, nrow(reg_cur))
      es_mismo_err <- (
        sem_ok &
        mod_reg == mod_val &
        suppressWarnings(as.numeric(reg_cur$Turno)) == tur_val &
        suppressWarnings(as.numeric(reg_cur$Valvula)) == vlv_val &
        grepl(lab_pat, as.character(reg_cur$Labor), ignore.case = TRUE) &
        grepl(cat_pat, as.character(reg_cur$Categoria_Error), ignore.case = TRUE) &
        !grepl("Corregido", as.character(reg_cur$Estado_Error), ignore.case = TRUE)
      )
      if (any(es_mismo_err, na.rm = TRUE)) {
        reg_limpio <- reg_cur[!replace_na(es_mismo_err, FALSE), , drop = FALSE]
        rv_errores_originales(reg_limpio)
        tryCatch(guardar_registro_errores_rds(reg_limpio), error = function(e) NULL)
      }
    }
    
    session$sendCustomMessage("closeNativeModal", list())
    removeModal()
    
    session$sendCustomMessage("showSonnerToast", list(
      type        = "success",
      title       = "Validado como correcto",
      description = sprintf("M%s-T%s-V%s (%s) fue retirada de errores y excluida del conteo del evaluador.",
                            mod_val, tur_val, vlv_val, if (es_mala) "Mala Evaluación" else "Error de Digitación")
    ))
  })

  # Guardado de edición directa por celda desde la tabla de puntos en Fase 2
  observeEvent(input$modal_inline_grid_save, {
    raw_json <- input$modal_inline_grid_save
    fila <- rv_dig_modal$row
    modo_act <- coalesce(rv_dig_modal$modo, "")
    req(!is.null(raw_json), nzchar(as.character(raw_json)), !is.null(fila), nrow(fila) > 0, modo_act %in% c("digitacion", "mala_eval"))
    
    payload <- tryCatch(jsonlite::fromJSON(as.character(raw_json), simplifyVector = FALSE), error = function(e) NULL)
    req(!is.null(payload), !is.null(payload$rows), length(payload$rows) > 0)
    
    is_flores <- identical(rv_dig_modal$labor, "flores")
    es_mala   <- identical(modo_act, "mala_eval")
    tur_val   <- suppressWarnings(as.numeric(if ("Turno" %in% names(fila)) fila$Turno[1] else NA))
    mod_val   <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(
      if ("Modulo" %in% names(fila)) fila$Modulo[1] else "", tur_val, es_camp_2026 = TRUE
    ))))
    vlv_val   <- suppressWarnings(as.numeric(if ("Valvula" %in% names(fila)) fila$Valvula[1] else NA))
    var_val   <- if ("VARIEDAD" %in% names(fila)) as.character(fila$VARIEDAD[1]) else ""
    
    obs_txt <- trimws(coalesce(as.character(payload$obs), ""))
    if (!nzchar(obs_txt)) {
      obs_txt <- if (es_mala) "Actualizado por mala evaluación" else "Actualizado por error de digitación"
    }
    
    bd_act <- datos_bd_completa()
    orig_list <- list()
    new_list  <- list()
    
    for (item in payload$rows) {
      sem_i <- suppressWarnings(as.integer(item$sem))
      pto_i <- suppressWarnings(as.integer(item$pto))
      fec_i <- if (!is.null(item$fecha) && nzchar(trimws(as.character(item$fecha)))) suppressWarnings(as.Date(trimws(as.character(item$fecha)))) else as.Date(NA)
      
      f_match <- obtener_filas_bd_valvula(
        df_bd            = bd_act,
        modulo_sel       = mod_val,
        turno_sel        = as.character(tur_val),
        valvula_sel      = as.character(vlv_val),
        variedad_sel     = var_val,
        labor_tipo       = rv_dig_modal$labor,
        sem_num          = sem_i,
        fecha_d          = fec_i,
        punto_sel        = pto_i,
        solo_fila_exacta = TRUE
      )
      if (is.null(f_match) || nrow(f_match) == 0) next
      r_orig <- f_match[1, , drop = FALSE]
      r_new  <- r_orig
      vals_map <- item$vals
      if (!is.null(vals_map) && length(vals_map) > 0) {
        for (cn in names(vals_map)) {
          if (cn %in% names(r_new)) {
            v_n <- suppressWarnings(as.numeric(vals_map[[cn]]))
            r_new[[cn]][1] <- if (!is.na(v_n) && v_n >= 0) v_n else 0
          }
        }
      }
      orig_list[[length(orig_list) + 1L]] <- r_orig
      new_list[[length(new_list) + 1L]]   <- r_new
    }
    
    if (length(orig_list) == 0) {
      session$sendCustomMessage("showSonnerToast", list(
        type = "error",
        title = "No se encontraron las filas a actualizar",
        description = "No se pudo localizar el registro exacto en Datos."
      ))
      return()
    }
    
    filas_orig   <- bind_rows(orig_list)
    filas_nuevas <- bind_rows(new_list)
    
    aplicar_edicion_bd_conteo(
      filas_orig      = filas_orig,
      filas_nuevas    = filas_nuevas,
      eliminar        = FALSE,
      categoria_error = coalesce(rv_dig_modal$categoria_edicion, if (es_mala) "Mala Evaluación" else "Error de Digitación"),
      detalle_error   = coalesce(rv_dig_modal$detalle_error_orig, ""),
      observacion_txt = obs_txt
    )
    
    # Marcar que esta válvula ya tuvo al menos un punto editado (bloquea "Validar como correcto")
    rv_dig_modal$ya_edito_punto <- TRUE
    
    r1 <- filas_nuevas[1, , drop = FALSE]
    fec_c <- extraer_solo_fecha(r1$Fecha[1])[1]
    sem_c <- if (!is.na(fec_c)) as.integer(lubridate::isoweek(fec_c)) else suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(r1$Semana[1]))))
    lab_arg <- if (is_flores) "Flores" else "Fases"
    lab_pat <- if (is_flores) "flores" else "fases"
    cat_pat <- if (es_mala) "mala evaluaci" else "digitaci|dispersi"
    
    # Re-validar automáticamente contra los umbrales 2026
    df_src_reval <- tryCatch(if (is_flores) datos_flores_raw() else datos_fases_raw(), error = function(e) NULL)
    df_reval <- tryCatch({
      if (is.null(df_src_reval) || nrow(df_src_reval) == 0) {
        tibble()
      } else if (es_mala) {
        identificar_mala_evaluacion(df_src_reval, tipo_eval = lab_arg, df_hist = hist_ref_auditoria(), umbral_pct = rv_audit$umbral_mala_eval)
      } else {
        identificar_errores_digitacion(df_src_reval, lab_arg, df_hist = hist_ref_auditoria())
      }
    }, error = function(e) tibble())
    
    sigue_en_error <- FALSE
    raw_valv_reval <- tibble()
    if (!is.null(df_reval) && nrow(df_reval) > 0) {
      f_rv <- extraer_solo_fecha(df_reval$Fecha)
      mod_rv <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(df_reval$Modulo, suppressWarnings(as.numeric(df_reval$Turno)), es_camp_2026 = TRUE))))
      keep_rv <- which(
        mod_rv == mod_val &
        suppressWarnings(as.numeric(df_reval$Turno)) == tur_val &
        suppressWarnings(as.numeric(df_reval$Valvula)) == vlv_val &
        (is.na(fec_c) | (!is.na(f_rv) & f_rv == fec_c))
      )
      if (length(keep_rv) > 0) {
        sigue_en_error <- TRUE
        raw_valv_reval <- df_reval[keep_rv, , drop = FALSE]
      }
    }
    
    n_pts_ed <- nrow(filas_nuevas)
    if (!sigue_en_error) {
      # Quitar filas hermanas no editadas ("Detectado") del log para dejar únicamente los puntos corregidos
      reg_cur <- rv_errores_originales()
      if (!is.null(reg_cur) && nrow(reg_cur) > 0) {
        mod_reg <- sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(reg_cur$Modulo, suppressWarnings(as.numeric(reg_cur$Turno)), es_camp_2026 = TRUE))))
        es_hermana_pend <- (
          suppressWarnings(as.integer(reg_cur$Semana_Num)) == sem_c &
          mod_reg == mod_val &
          suppressWarnings(as.numeric(reg_cur$Turno)) == tur_val &
          suppressWarnings(as.numeric(reg_cur$Valvula)) == vlv_val &
          grepl(lab_pat, as.character(reg_cur$Labor), ignore.case = TRUE) &
          grepl(cat_pat, as.character(reg_cur$Categoria_Error), ignore.case = TRUE) &
          !grepl("Corregido", as.character(reg_cur$Estado_Error), ignore.case = TRUE)
        )
        if (any(es_hermana_pend, na.rm = TRUE)) {
          reg_limpio <- reg_cur[!replace_na(es_hermana_pend, FALSE), , drop = FALSE]
          rv_errores_originales(reg_limpio)
          tryCatch(guardar_registro_errores_rds(reg_limpio), error = function(e) NULL)
        }
      }
      
      session$sendCustomMessage("closeNativeModal", list())
      removeModal()
      session$sendCustomMessage("showSonnerToast", list(
        type        = "success",
        title       = "Corrección guardada · Válvula validada",
        description = sprintf("M%s-T%s-V%s (%d %s) ya cumple los umbrales 2026 y salió de errores. Observación guardada: '%s'.",
                              mod_val, tur_val, vlv_val, n_pts_ed, if (n_pts_ed == 1L) "punto" else "puntos", obs_txt)
      ))
    } else {
      rv_dig_modal$serie <- construir_serie_historica_valvula(
        df_hist      = hist_ref_auditoria(),
        df_actual    = datos_bd_completa(),
        modulo_sel   = mod_val,
        turno_sel    = as.character(tur_val),
        valvula_sel  = as.character(vlv_val),
        variedad_sel = var_val,
        labor_tipo   = rv_dig_modal$labor
      )
      if (!es_mala && nrow(raw_valv_reval) > 0) {
        rv_dig_modal$ptos_error_vec <- sort(unique(na.omit(suppressWarnings(as.integer(raw_valv_reval$Punto)))))
        pto_map_new <- list()
        if ("Punto" %in% names(raw_valv_reval) && "Tipo de Inconsistencia" %in% names(raw_valv_reval)) {
          for (ii in seq_len(nrow(raw_valv_reval))) {
            pi_c <- as.character(suppressWarnings(as.integer(raw_valv_reval$Punto[ii])))
            if (!is.na(pi_c) && nzchar(pi_c)) {
              pto_map_new[[pi_c]] <- paste(c(pto_map_new[[pi_c]], as.character(raw_valv_reval$`Tipo de Inconsistencia`[ii])), collapse = " ; ")
            }
          }
        }
        rv_dig_modal$pto_err_map <- pto_map_new
      }
      session$sendCustomMessage("showSonnerToast", list(
        type        = "info",
        title       = "Corrección guardada · Aún con observación",
        description = sprintf("M%s-T%s-V%s actualizada (%d %s), pero aún supera los umbrales 2026. Puedes seguir ajustando las celdas.",
                              mod_val, tur_val, vlv_val, n_pts_ed, if (n_pts_ed == 1L) "punto" else "puntos")
      ))
    }
  })

  observeEvent(input$tabla_audit_digitacion_rows_selected, {
    sel_idx <- input$tabla_audit_digitacion_rows_selected
    req(length(sel_idx) > 0)
    idx <- sel_idx[1]
    
    is_flores <- (rv_audit$labor == "flores")
    df_disp <- if (is_flores) datos_flores_digitacion_display() else datos_fases_digitacion_display()
    req(!is.null(df_disp), nrow(df_disp) >= idx)
    
    fila <- df_disp[idx, , drop = FALSE]
    
    # Limpiar selección en DT para permitir volver a hacer clic en la misma fila
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_audit_digitacion"), NULL), error = function(e) NULL)
    
    mod_val <- if ("Modulo" %in% names(fila)) as.character(fila$Modulo[1]) else ""
    tur_val <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
    vlv_val <- if ("Valvula" %in% names(fila)) as.character(fila$Valvula[1]) else ""
    var_val <- if ("VARIEDAD" %in% names(fila)) as.character(fila$VARIEDAD[1]) else ""
    fec_raw <- if ("Fecha" %in% names(fila)) fila$Fecha[1] else NA
    fec_val <- extraer_solo_fecha(fec_raw)[1]
    nom_val <- if ("Nombres" %in% names(fila)) as.character(fila$Nombres[1]) else "-"
    err_val <- if ("Resumen Error" %in% names(fila)) as.character(fila$`Resumen Error`[1]) else if ("Tipo de Inconsistencia" %in% names(fila)) as.character(fila$`Tipo de Inconsistencia`[1]) else "Inconsistencia de digitación"
    cat_val <- if ("Variables con Error" %in% names(fila)) paste0("Dispersión 2026 · ", as.character(fila$`Variables con Error`[1])) else if ("Categoría" %in% names(fila)) as.character(fila$`Categoría`[1]) else "Digitación"
    sev_val <- if ("Severidad" %in% names(fila)) as.character(fila$Severidad[1]) else "Media"
    
    # Recuperar todos los puntos con error de esta válvula desde el dataset sin agrupar
    df_raw_dig <- if (is_flores) datos_flores_digitacion() else datos_fases_digitacion()
    raw_valv <- tibble()
    if (!is.null(df_raw_dig) && nrow(df_raw_dig) > 0) {
      f_rd <- extraer_solo_fecha(df_raw_dig$Fecha)
      keep_rv <- which(
        as.character(df_raw_dig$Modulo) == mod_val &
        suppressWarnings(as.numeric(df_raw_dig$Turno)) == suppressWarnings(as.numeric(tur_val)) &
        suppressWarnings(as.numeric(df_raw_dig$Valvula)) == suppressWarnings(as.numeric(vlv_val)) &
        (is.na(fec_val) | (!is.na(f_rd) & f_rd == fec_val))
      )
      if (length(keep_rv) > 0) raw_valv <- df_raw_dig[keep_rv, , drop = FALSE]
    }
    
    ptos_err_vec <- if (nrow(raw_valv) > 0 && "Punto" %in% names(raw_valv)) {
      sort(unique(na.omit(suppressWarnings(as.integer(raw_valv$Punto)))))
    } else if ("Punto" %in% names(fila)) {
      na.omit(suppressWarnings(as.integer(fila$Punto[1])))
    } else integer(0)
    
    # Mapa punto -> texto de error específico de ese punto (para resaltar variables exactas por punto)
    pto_err_map <- list()
    if (nrow(raw_valv) > 0 && "Punto" %in% names(raw_valv) && "Tipo de Inconsistencia" %in% names(raw_valv)) {
      for (ii in seq_len(nrow(raw_valv))) {
        pi_c <- as.character(suppressWarnings(as.integer(raw_valv$Punto[ii])))
        if (!is.na(pi_c) && nzchar(pi_c)) {
          pto_err_map[[pi_c]] <- paste(c(pto_err_map[[pi_c]], as.character(raw_valv$`Tipo de Inconsistencia`[ii])), collapse = " ; ")
        }
      }
    }
    err_all_txt <- if (nrow(raw_valv) > 0 && "Tipo de Inconsistencia" %in% names(raw_valv)) {
      paste(unique(as.character(raw_valv$`Tipo de Inconsistencia`)), collapse = " ; ")
    } else err_val
    
    pto_val <- if (length(ptos_err_vec) > 0) ptos_err_vec[1] else NA_integer_
    fila_pto1 <- if (nrow(raw_valv) > 0) raw_valv[1, , drop = FALSE] else fila
    tot_raw_v <- if ("TOTAL ORGANOS" %in% names(fila_pto1)) suppressWarnings(as.numeric(fila_pto1$`TOTAL ORGANOS`[1])) else NA_real_
    mues_f_v  <- extraer_muestra_bd(fila_pto1, tipo_eval = if (is_flores) "Flores" else "Fases")[1]
    tot_val   <- if (!is.na(tot_raw_v) && !is.na(mues_f_v) && mues_f_v > 0) round(tot_raw_v / mues_f_v, 1) else tot_raw_v
    
    serie_hist <- construir_serie_historica_valvula(
      df_hist      = hist_ref_auditoria(),
      df_actual    = datos_bd_completa(),
      modulo_sel   = mod_val,
      turno_sel    = tur_val,
      valvula_sel  = vlv_val,
      variedad_sel = var_val,
      labor_tipo   = rv_audit$labor
    )
    
    rv_dig_modal$row            <- fila
    rv_dig_modal$labor          <- rv_audit$labor
    rv_dig_modal$serie          <- serie_hist
    rv_dig_modal$modo           <- "digitacion"
    rv_dig_modal$ptos_error_vec <- ptos_err_vec
    rv_dig_modal$pto_err_map    <- pto_err_map
    
    # Calcular métricas diagnósticas rápidas para las tarjetas del modal
    sem_obs <- if (!is.na(fec_val)) as.integer(lubridate::isoweek(fec_val)) else NA_integer_
    anio_obs <- if (!is.na(fec_val)) as.integer(lubridate::isoyear(fec_val)) else NA_integer_
    
    # Edición directa por celda en la tabla (sin abrir cajón aparte)
    rv_dig_modal$filas_edicion      <- NULL
    rv_dig_modal$edit_row_key       <- NULL
    rv_dig_modal$edit_row_lbl       <- ""
    rv_dig_modal$ya_edito_punto     <- FALSE
    rv_dig_modal$categoria_edicion  <- "Error de Digitación"
    rv_dig_modal$detalle_error_orig <- err_all_txt
    
    # Punto par (P1 vs P2) dentro de la MISMA SEMANA y válvula
    par_val <- NA_real_
    par_pto <- NA_integer_
    if (nrow(serie_hist) > 0 && !is.na(pto_val)) {
      df_misma <- serie_hist %>%
        filter(
          (!is.na(sem_obs) & !is.na(Semana_Num) & Semana_Num == sem_obs & (is.na(anio_obs) | is.na(Anio_Num) | Anio_Num == anio_obs)) |
            (is.na(sem_obs) & !is.na(fec_val) & !is.na(Fecha_Date) & Fecha_Date == fec_val)
        ) %>%
        filter(!is.na(Punto), Punto != pto_val, Punto %in% c(1L, 2L))
      if (nrow(df_misma) > 0) {
        par_val <- round(df_misma$Organos_Planta[1], 1)
        par_pto <- df_misma$Punto[1]
      }
    }
    
    # Promedio histórico de las últimas 4 semanas previas al registro observado (Σ órganos / Σ muestra)
    prom_hist <- NA_real_
    n_sems_hist <- 0L
    rango_sems_txt <- "Sin historial previo"
    if (nrow(serie_hist) > 0) {
      sems_unicas <- sort(unique(na.omit(serie_hist$Semana_Num)))
      n_sems_hist <- length(sems_unicas)
      if (n_sems_hist > 0) {
        rango_sems_txt <- if (n_sems_hist == 1) paste0("Sem ", sems_unicas[1]) else paste0("S", min(sems_unicas), " – S", max(sems_unicas))
      }
      df_prev <- serie_hist %>%
        filter(
          (!is.na(anio_obs) & !is.na(sem_obs) & (Anio_Num < anio_obs | (Anio_Num == anio_obs & Semana_Num < sem_obs))) |
            (is.na(sem_obs) & !is.na(fec_val) & !is.na(Fecha_Date) & Fecha_Date < fec_val)
        )
      if (nrow(df_prev) > 0) {
        sems_prev_4 <- tail(sort(unique(na.omit(df_prev$Semana_Num))), 4)
        df_prev_4 <- if (length(sems_prev_4) > 0) df_prev %>% filter(Semana_Num %in% sems_prev_4) else df_prev
        s_m_p4 <- sum(df_prev_4$Muestra[!is.na(df_prev_4$Muestra) & df_prev_4$Muestra > 0], na.rm = TRUE)
        prom_hist <- if (s_m_p4 > 0) round(sum(df_prev_4$Total_Organos, na.rm = TRUE) / s_m_p4, 1) else round(mean(df_prev_4$Total_Organos, na.rm = TRUE), 1)
      }
    }
    
    delta_hist_txt <- if (!is.na(tot_val) && !is.na(prom_hist) && prom_hist > 0) {
      pct <- round(((tot_val - prom_hist) / prom_hist) * 100, 1)
      sprintf("%+.1f%% vs prom. previo", pct)
    } else {
      "Sin referencia previa"
    }
    
    delta_par_txt <- if (!is.na(tot_val) && !is.na(par_val) && max(tot_val, par_val) > 0) {
      pct_p <- round((abs(tot_val - par_val) / max(tot_val, par_val)) * 100, 1)
      sprintf("Δ %.1f%% vs P%d (misma sem.)", pct_p, par_pto)
    } else {
      "Sin punto par en semana"
    }
    
    sev_cls <- if (grepl("Alta", sev_val, ignore.case = TRUE)) {
      "is-alta"
    } else if (grepl("Media", sev_val, ignore.case = TRUE)) {
      "is-media"
    } else if (grepl("Observ", sev_val, ignore.case = TRUE)) {
      "is-obs"
    } else {
      "is-baja"
    }
    
    fec_lbl <- if (!is.na(fec_val)) format(fec_val, "%d/%m/%Y") else as.character(fec_raw)
    labor_lbl <- if (is_flores) "Conteo de Flores" else "Conteo de Fases"
    
    showModal(modalDialog(
      title = tags$div(
        class = "dig-modal-header",
        tags$div(
          class = "dig-modal-header-left",
          tags$div(
            tags$div(
              class = "dig-modal-title-row",
              tags$span(class = "dig-modal-title", sprintf("Error de Digitación · M%s-T%s-V%s", mod_val, tur_val, vlv_val)),
              if (nzchar(var_val)) tags$span(class = "dig-modal-var-pill", var_val),
              tags$span(class = paste0("dig-modal-labor-pill ", if (is_flores) "is-flores" else "is-fases"), labor_lbl)
            ),
            tags$div(
              class = "dig-modal-subtitle",
              sprintf("Punto %s · Fecha: %s%s · Evaluador: %s",
                      ifelse(is.na(pto_val), "-", as.character(pto_val)),
                      fec_lbl,
                      if (!is.na(sem_obs)) sprintf(" (Sem %d)", sem_obs) else "",
                      nom_val)
            )
          )
        )
      ),
      size = "l",
      easyClose = TRUE,
      fade = TRUE,
      footer = tagList(
        ek_barra_guardado_footer(es_mala_b = FALSE),
        modalButton("Cerrar")
      ),
      tags$div(
        class = "dig-modal-body",
        # Banner de diagnóstico de la observación
        tags$div(
          class = paste("dig-modal-banner", sev_cls),
          tags$div(
            class = "dig-modal-banner-left",
            tags$span(class = paste("dig-modal-banner-dot", sev_cls)),
            tags$div(
              tags$div(class = "dig-modal-banner-title", err_val),
              tags$div(class = "dig-modal-banner-sub", paste0("Categoría: ", cat_val))
            )
          ),
          tags$span(class = paste("dig-modal-sev-badge", sev_cls), sev_val)
        ),
        
        # 4 KPIs de contexto
        tags$div(
          class = "dig-modal-kpis",
          tags$div(
            class = "dig-modal-kpi is-alert",
            tags$span(class = "dig-modal-kpi-lbl", paste0("Observado (P", ifelse(is.na(pto_val), "?", pto_val), ")")),
            tags$span(class = "dig-modal-kpi-val", if (!is.na(tot_val)) paste0(format(round(tot_val, 1), big.mark = ","), " órg./pl.") else "-"),
            tags$span(class = "dig-modal-kpi-sub", delta_hist_txt)
          ),
          tags$div(
            class = "dig-modal-kpi",
            tags$span(class = "dig-modal-kpi-lbl", if (!is.na(par_pto)) paste0("Punto Par Sem. (P", par_pto, ")") else "Punto Par Sem."),
            tags$span(class = "dig-modal-kpi-val", if (!is.na(par_val)) paste0(format(round(par_val, 1), big.mark = ","), " órg./pl.") else "N/A"),
            tags$span(class = "dig-modal-kpi-sub", delta_par_txt)
          ),
          tags$div(
            class = "dig-modal-kpi",
            tags$span(class = "dig-modal-kpi-lbl", "Prom. Prev. (Últ. 4 sem)"),
            tags$span(class = "dig-modal-kpi-val", if (!is.na(prom_hist)) paste0(format(prom_hist, big.mark = ","), " órg./pl.") else "N/A"),
            tags$span(class = "dig-modal-kpi-sub", "Referencia histórica válvula")
          ),
          tags$div(
            class = "dig-modal-kpi",
            tags$span(class = "dig-modal-kpi-lbl", "Semanas en Historial"),
            tags$span(class = "dig-modal-kpi-val", paste0(n_sems_hist, " sem.")),
            tags$span(class = "dig-modal-kpi-sub", rango_sems_txt)
          )
        ),
        
        # Contenedor del gráfico interactivo con selector de fase o Total Órganos
        tags$div(
          class = "dig-modal-chart-card",
          tags$div(
            class = "dig-modal-chart-toolbar",
            tags$div(
              class = "dig-modal-chart-title",
              style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
              tags$span("Secuencia Semanal (P1 vs P2)"),
              tags$div(
                style = "min-width: 185px;",
                selectInput(
                  "modal_dig_metrica_seq",
                  label = NULL,
                  choices = if (is_flores) {
                    c("Total Órganos (B + F)" = "Total_Organos", "Botones Florales" = "Botones Florales", "Flores" = "Flores", "Yemas Hinchadas" = "Yemas Hinchadas")
                  } else {
                    c("Total Órganos" = "Total_Organos", "Bayas Pequeñas" = "Bayas Pequeñas", "Bayas Grandes Verdes" = "Bayas Grandes Verdes", "Fase 1" = "Fase 1", "Fase 2" = "Fase 2", "Bayas Cremas" = "Bayas Cremas", "Bayas Maduras" = "Bayas Maduras", "Bayas Cosechables" = "Bayas Cosechables")
                  },
                  selected = "Total_Organos",
                  selectize = FALSE,
                  width = "195px"
                )
              )
            ),
            tags$span(
              class = "dig-modal-chart-badge",
              "Validación P1 vs P2 · Misma semana y válvula"
            )
          ),
          plotlyOutput("plot_modal_tendencia_dig", height = "275px")
        ),
        
        # Tabla de puntos de la válvula (clic en cualquier fila para editar ese punto inline)
        uiOutput("ui_modal_dig_tabla_hist"),
        
        # Editor progresivo (aparece solo al hacer clic en una fila de la tabla)
        uiOutput("ui_modal_dig_editor_inline")
      )
    ))
  })
  
  # Modal de Tendencia Histórica Agrupada al hacer clic en fila u observación de Mala Evaluación
  observeEvent(input$tabla_audit_mala_eval_rows_selected, {
    sel_idx <- input$tabla_audit_mala_eval_rows_selected
    req(length(sel_idx) > 0)
    idx <- sel_idx[1]
    
    is_flores <- (rv_audit$labor == "flores")
    df_disp <- if (is_flores) datos_flores_mala_eval_display() else datos_fases_mala_eval_display()
    req(!is.null(df_disp), nrow(df_disp) >= idx)
    
    fila <- df_disp[idx, , drop = FALSE]
    
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_audit_mala_eval"), NULL), error = function(e) NULL)
    
    mod_val  <- if ("Modulo" %in% names(fila)) as.character(fila$Modulo[1]) else ""
    tur_val  <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
    vlv_val  <- if ("Valvula" %in% names(fila)) as.character(fila$Valvula[1]) else ""
    var_val  <- if ("VARIEDAD" %in% names(fila)) as.character(fila$VARIEDAD[1]) else ""
    fec_raw  <- if ("Fecha" %in% names(fila)) fila$Fecha[1] else NA
    fec_val  <- extraer_solo_fecha(fec_raw)[1]
    sem_txt  <- if ("Semana" %in% names(fila)) as.character(fila$Semana[1]) else ""
    sem_obs  <- suppressWarnings(as.integer(gsub("[^0-9]+", "", sem_txt)))
    if (is.na(sem_obs) && !is.na(fec_val)) sem_obs <- as.integer(lubridate::isoweek(fec_val))
    sem_ant_txt <- if ("Sem. Ant." %in% names(fila)) as.character(fila$`Sem. Ant.`[1]) else "Anterior"
    nom_val  <- if ("Nombres" %in% names(fila)) as.character(fila$Nombres[1]) else "-"
    obs_val  <- if ("Observación" %in% names(fila)) as.character(fila$`Observación`[1]) else "Variación histórica significativa"
    sev_val  <- if ("Severidad" %in% names(fila)) as.character(fila$Severidad[1]) else "Media"
    pts_val  <- if ("Puntos" %in% names(fila)) as.integer(fila$Puntos[1]) else NA_integer_
    det_pts  <- if ("Detalle Puntos" %in% names(fila)) as.character(fila$`Detalle Puntos`[1]) else "-"
    prom_cur <- if ("Prom. Actual" %in% names(fila)) suppressWarnings(as.numeric(fila$`Prom. Actual`[1])) else NA_real_
    prom_ant <- if ("Prom. Anterior" %in% names(fila)) suppressWarnings(as.numeric(fila$`Prom. Anterior`[1])) else NA_real_
    prom_4s  <- if ("Prom. Hist. (4 sem)" %in% names(fila)) suppressWarnings(as.numeric(fila$`Prom. Hist. (4 sem)`[1])) else NA_real_
    var_txt  <- if ("Var. vs Anterior (%)" %in% names(fila)) as.character(fila$`Var. vs Anterior (%)`[1]) else "-"
    dmax_val <- if ("Δ Máx (%)" %in% names(fila)) suppressWarnings(as.numeric(fila$`Δ Máx (%)`[1])) else NA_real_
    
    serie_hist <- construir_serie_historica_valvula(
      df_hist      = hist_ref_auditoria(),
      df_actual    = datos_bd_completa(),
      modulo_sel   = mod_val,
      turno_sel    = tur_val,
      valvula_sel  = vlv_val,
      variedad_sel = var_val,
      labor_tipo   = rv_audit$labor
    )
    
    rv_dig_modal$row   <- fila
    rv_dig_modal$labor <- rv_audit$labor
    rv_dig_modal$serie <- serie_hist
    rv_dig_modal$modo  <- "mala_eval"
    
    # Edición directa por celda en la tabla de puntos de la semana observada
    rv_dig_modal$filas_edicion      <- NULL
    rv_dig_modal$edit_row_key       <- NULL
    rv_dig_modal$edit_row_lbl       <- ""
    rv_dig_modal$ya_edito_punto     <- FALSE
    rv_dig_modal$categoria_edicion  <- "Mala Evaluación"
    rv_dig_modal$detalle_error_orig <- obs_val
    
    n_sems_hist <- 0L
    rango_sems_txt <- "Sin historial previo"
    if (nrow(serie_hist) > 0) {
      sems_unicas <- sort(unique(na.omit(serie_hist$Semana_Num)))
      n_sems_hist <- length(sems_unicas)
      if (n_sems_hist > 0) {
        rango_sems_txt <- if (n_sems_hist == 1) paste0("Sem ", sems_unicas[1]) else paste0("S", min(sems_unicas), " – S", max(sems_unicas))
      }
    }
    
    dif_abs_txt <- if (!is.na(prom_cur) && !is.na(prom_ant)) {
      sprintf("%+.1f órg./pl. vs %s", prom_cur - prom_ant, sem_ant_txt)
    } else {
      "-"
    }
    
    delta_4s_txt <- if (!is.na(prom_cur) && !is.na(prom_4s) && prom_4s > 0) {
      sprintf("%+.1f%% vs prom. 4 sem", round(((prom_cur - prom_4s) / prom_4s) * 100, 1))
    } else {
      "Referencia histórica válvula"
    }
    
    sev_cls <- if (grepl("Alta", sev_val, ignore.case = TRUE)) "is-alta" else "is-media"
    fec_lbl <- if (!is.na(fec_val)) format(fec_val, "%d/%m/%Y") else as.character(fec_raw)
    labor_lbl <- if (is_flores) "Conteo de Flores" else "Conteo de Fases"
    
    showModal(modalDialog(
      title = tags$div(
        class = "dig-modal-header",
        tags$div(
          class = "dig-modal-header-left",
          tags$div(
            tags$div(
              class = "dig-modal-title-row",
              tags$span(class = "dig-modal-title", sprintf("Mala Evaluación · M%s-T%s-V%s", mod_val, tur_val, vlv_val)),
              if (nzchar(var_val)) tags$span(class = "dig-modal-var-pill", var_val),
              tags$span(class = paste0("dig-modal-labor-pill ", if (is_flores) "is-flores" else "is-fases"), labor_lbl)
            ),
            tags$div(
              class = "dig-modal-subtitle",
              sprintf("Agrupado (%s: %s) · %s (%s) · Evaluador(es): %s",
                      ifelse(is.na(pts_val), "-", paste0(pts_val, " pts")),
                      det_pts,
                      if (nzchar(sem_txt)) sem_txt else paste0("Sem ", sem_obs),
                      fec_lbl,
                      nom_val)
            )
          )
        )
      ),
      size = "l",
      easyClose = TRUE,
      fade = TRUE,
      footer = tagList(
        ek_barra_guardado_footer(es_mala_b = TRUE),
        modalButton("Cerrar")
      ),
      tags$div(
        class = "dig-modal-body",
        # Banner de diagnóstico
        tags$div(
          class = paste("dig-modal-banner", sev_cls),
          tags$div(
            class = "dig-modal-banner-left",
            tags$span(class = paste("dig-modal-banner-dot", sev_cls)),
            tags$div(
              tags$div(class = "dig-modal-banner-title", obs_val),
              tags$div(class = "dig-modal-banner-sub", sprintf("Validación: Agrupado de todos los puntos por Módulo-Turno-Válvula vs Histórico (umbral ≥ %d%%)", rv_audit$umbral_mala_eval))
            )
          ),
          tags$span(class = paste("dig-modal-sev-badge", sev_cls), sev_val)
        ),
        
        # 4 KPIs de contexto
        tags$div(
          class = "dig-modal-kpis",
          tags$div(
            class = "dig-modal-kpi is-alert",
            tags$span(class = "dig-modal-kpi-lbl", paste0("Actual (", if (nzchar(sem_txt)) sem_txt else paste0("S", sem_obs), ")")),
            tags$span(class = "dig-modal-kpi-val", if (!is.na(prom_cur)) paste0(format(round(prom_cur, 1), big.mark = ","), " órg./pl.") else "-"),
            tags$span(class = "dig-modal-kpi-sub", paste0(var_txt, if (!is.na(dmax_val)) sprintf(" (Δ %.1f%%)", dmax_val) else ""))
          ),
          tags$div(
            class = "dig-modal-kpi",
            tags$span(class = "dig-modal-kpi-lbl", paste0("Eval. Anterior (", sem_ant_txt, ")")),
            tags$span(class = "dig-modal-kpi-val", if (!is.na(prom_ant)) paste0(format(round(prom_ant, 1), big.mark = ","), " órg./pl.") else "N/A"),
            tags$span(class = "dig-modal-kpi-sub", dif_abs_txt)
          ),
          tags$div(
            class = "dig-modal-kpi",
            tags$span(class = "dig-modal-kpi-lbl", "Prom. Prev. (Últ. 4 sem)"),
            tags$span(class = "dig-modal-kpi-val", if (!is.na(prom_4s)) paste0(format(round(prom_4s, 1), big.mark = ","), " órg./pl.") else "N/A"),
            tags$span(class = "dig-modal-kpi-sub", delta_4s_txt)
          ),
          tags$div(
            class = "dig-modal-kpi",
            tags$span(class = "dig-modal-kpi-lbl", "Puntos / Historial"),
            tags$span(class = "dig-modal-kpi-val", sprintf("%s pts · %d sem.", ifelse(is.na(pts_val), "-", as.character(pts_val)), n_sems_hist)),
            tags$span(class = "dig-modal-kpi-sub", rango_sems_txt)
          )
        ),
        
        # Contenedor del gráfico interactivo agrupado vs histórico con selector de fase o Total Órganos
        tags$div(
          class = "dig-modal-chart-card",
          tags$div(
            class = "dig-modal-chart-toolbar",
            tags$div(
              class = "dig-modal-chart-title",
              style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
              tags$span("Evolución Histórica Agrupada"),
              tags$div(
                style = "min-width: 185px;",
                selectInput(
                  "modal_dig_metrica_seq",
                  label = NULL,
                  choices = if (is_flores) {
                    c("Total Órganos (B + F)" = "Total_Organos", "Botones Florales" = "Botones Florales", "Flores" = "Flores", "Yemas Hinchadas" = "Yemas Hinchadas")
                  } else {
                    c("Total Órganos" = "Total_Organos", "Bayas Pequeñas" = "Bayas Pequeñas", "Bayas Grandes Verdes" = "Bayas Grandes Verdes", "Fase 1" = "Fase 1", "Fase 2" = "Fase 2", "Bayas Cremas" = "Bayas Cremas", "Bayas Maduras" = "Bayas Maduras", "Bayas Cosechables" = "Bayas Cosechables")
                  },
                  selected = "Total_Organos",
                  selectize = FALSE,
                  width = "195px"
                )
              )
            ),
            tags$span(
              class = "dig-modal-chart-badge is-mala",
              "Módulo-Turno-Válvula vs Histórico"
            )
          ),
          plotlyOutput("plot_modal_tendencia_dig", height = "275px")
        ),
        
        # Tabla semanal clicable (clic en cualquier semana para editar sus puntos inline)
        uiOutput("ui_modal_dig_tabla_hist"),
        
        # Editor progresivo (aparece solo al hacer clic en una fila de la tabla)
        uiOutput("ui_modal_dig_editor_inline")
      )
    ))
  })
  
  output$plot_modal_tendencia_dig <- renderPlotly({
    serie <- rv_dig_modal$serie
    fila  <- rv_dig_modal$row
    modo_modal <- if (!is.null(rv_dig_modal$modo)) rv_dig_modal$modo else "digitacion"
    req(!is.null(fila))
    
    if (is.null(serie) || nrow(serie) == 0) {
      return(
        plot_ly() %>%
          layout(
            annotations = list(
              list(
                text = "No se encontraron registros históricos previos para esta válvula.",
                x = 0.5, y = 0.5, xref = "paper", yref = "paper",
                showarrow = FALSE, font = list(size = 13, color = "#64748B")
              )
            ),
            xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
            paper_bgcolor = "#FFFFFF", plot_bgcolor = "#FFFFFF"
          ) %>%
          plotly::config(displayModeBar = FALSE)
      )
    }
    
    is_flores <- identical(rv_dig_modal$labor, "flores")
    met_sel <- input$modal_dig_metrica_seq %||% "Total_Organos"
    if (!identical(met_sel, "Total_Organos") && !(met_sel %in% names(serie))) {
      met_sel <- "Total_Organos"
    }
    met_lbl <- if (identical(met_sel, "Total_Organos")) {
      if (is_flores) "Órganos Florales" else "Total Órganos"
    } else {
      met_sel
    }
    
    # Eje X ordenado cronológicamente por (Anio_Num, Semana_Num, Fecha_Date)
    df_x <- serie %>%
      mutate(
        Anio_Ord = if ("Anio_Num" %in% names(.)) Anio_Num else ifelse(!is.na(Fecha_Date), as.integer(lubridate::isoyear(Fecha_Date)), 2026L),
        Clave_X = ifelse(
          !is.na(Semana_Num),
          sprintf("S%02d", Semana_Num),
          format(Fecha_Date, "%d/%m")
        ),
        Valor_Raw = if (identical(met_sel, "Total_Organos")) Total_Organos else suppressWarnings(as.numeric(.data[[met_sel]])),
        Valor_Pl  = if (identical(met_sel, "Total_Organos")) {
          Organos_Planta
        } else {
          ifelse(!is.na(Muestra) & Muestra > 0, round(Valor_Raw / Muestra, 2), round(Valor_Raw, 1))
        }
      ) %>%
      arrange(Anio_Ord, Semana_Num, Fecha_Date, Punto)
    
    # Si hay más de un año en la serie, incluir año corto en Clave_X para evitar colisiones
    if (length(unique(na.omit(df_x$Anio_Ord))) > 1) {
      df_x <- df_x %>%
        mutate(Clave_X = ifelse(!is.na(Semana_Num), sprintf("S%02d-%02d", Semana_Num, Anio_Ord %% 100L), Clave_X))
    }
    
    niveles_x <- unique(df_x$Clave_X)
    df_x <- df_x %>%
      mutate(
        Clave_X = factor(Clave_X, levels = niveles_x),
        Fecha_Txt = ifelse(!is.na(Fecha_Date), format(Fecha_Date, "%d/%m/%Y"), "-")
      )
    
    if (identical(modo_modal, "mala_eval")) {
      # ------------------------------------------------------------------------
      # MODO MALA EVALUACIÓN: Tendencia histórica agrupada (todos los puntos por M-T-V)
      # ------------------------------------------------------------------------
      sem_txt_f <- if ("Semana" %in% names(fila)) as.character(fila$Semana[1]) else ""
      fec_obs   <- if ("Fecha" %in% names(fila)) extraer_solo_fecha(fila$Fecha[1])[1] else as.Date(NA)
      sem_obs   <- suppressWarnings(as.integer(gsub("[^0-9]+", "", sem_txt_f)))
      if (is.na(sem_obs) && !is.na(fec_obs)) sem_obs <- as.integer(lubridate::isoweek(fec_obs))
      anio_obs  <- if (!is.na(fec_obs)) as.integer(lubridate::isoyear(fec_obs)) else NA_integer_
      sem_ant_txt <- if ("Sem. Ant." %in% names(fila)) as.character(fila$`Sem. Ant.`[1]) else ""
      sem_ant_num <- suppressWarnings(as.integer(gsub("[^0-9]+", "", sem_ant_txt)))
      
      df_grp <- df_x %>%
        group_by(Anio_Ord, Semana_Num, Clave_X) %>%
        summarise(
          Fecha_Max = if (any(!is.na(Fecha_Date))) max(Fecha_Date, na.rm = TRUE) else as.Date(NA),
          N_Puntos  = n(),
          Det_Pts   = {
            ps <- sort(unique(na.omit(Punto)))
            if (length(ps) > 0) paste0("P", ps, collapse = ", ") else "-"
          },
          Evaluadores = {
            ns <- unique(trimws(Nombres[nzchar(trimws(Nombres))]))
            if (length(ns) > 0) paste(ns, collapse = " / ") else "-"
          },
          Sum_Org   = round(sum(Valor_Raw, na.rm = TRUE), 1),
          Sum_Mues  = sum(Muestra[!is.na(Muestra) & Muestra > 0], na.rm = TRUE),
          Prom_Org  = ifelse(Sum_Mues > 0, round(Sum_Org / Sum_Mues, 1), round(mean(Valor_Raw, na.rm = TRUE), 1)),
          Bot   = ifelse(Sum_Mues > 0, round(sum(`Botones Florales`, na.rm = TRUE) / Sum_Mues, 1), 0),
          Flo   = ifelse(Sum_Mues > 0, round(sum(Flores, na.rm = TRUE) / Sum_Mues, 1), 0),
          BPeq  = ifelse(Sum_Mues > 0, round(sum(`Bayas Pequeñas`, na.rm = TRUE) / Sum_Mues, 1), 0),
          BGra  = ifelse(Sum_Mues > 0, round(sum(`Bayas Grandes Verdes`, na.rm = TRUE) / Sum_Mues, 1), 0),
          F1    = ifelse(Sum_Mues > 0, round(sum(`Fase 1`, na.rm = TRUE) / Sum_Mues, 1), 0),
          F2    = ifelse(Sum_Mues > 0, round(sum(`Fase 2`, na.rm = TRUE) / Sum_Mues, 1), 0),
          BCrem = ifelse(Sum_Mues > 0, round(sum(`Bayas Cremas`, na.rm = TRUE) / Sum_Mues, 1), 0),
          BMad  = ifelse(Sum_Mues > 0, round(sum(`Bayas Maduras`, na.rm = TRUE) / Sum_Mues, 1), 0),
          .groups = "drop"
        ) %>%
        arrange(Anio_Ord, Semana_Num) %>%
        mutate(
          Clave_X = factor(as.character(Clave_X), levels = as.character(Clave_X)),
          Fecha_Txt = ifelse(!is.na(Fecha_Max), format(Fecha_Max, "%d/%m/%Y"), "-"),
          Prev_Org = lag(Prom_Org),
          Var_Prev_Txt = ifelse(
            !is.na(Prev_Org) & Prev_Org > 0,
            sprintf("%+.1f%% vs sem. ant.", ((Prom_Org - Prev_Org) / Prev_Org) * 100),
            "Sin sem. previa"
          ),
          Es_Observado = !is.na(sem_obs) & Semana_Num == sem_obs & (is.na(anio_obs) | Anio_Ord == anio_obs),
          Hover_Txt = if (is_flores) {
            sprintf(
              "<b>%s (%s) • %d pto(s): %s</b><br>%s: <b>%s /pl</b> (%s / %s muestras • %s)<br>Botones: %s/pl | Flores: %s/pl<br>Evaluador(es): %s",
              as.character(Clave_X), Fecha_Txt, N_Puntos, Det_Pts, met_lbl,
              format(Prom_Org, big.mark = ","), format(Sum_Org, big.mark = ","), format(Sum_Mues, big.mark = ","), Var_Prev_Txt,
              format(Bot, big.mark = ","), format(Flo, big.mark = ","),
              Evaluadores
            )
          } else {
            sprintf(
              "<b>%s (%s) • %d pto(s): %s</b><br>%s: <b>%s /pl</b> (%s / %s muestras • %s)<br>B.Peq: %s/pl | B.Gr: %s/pl | F1: %s/pl | F2: %s/pl<br>Cremas: %s/pl | Maduras: %s/pl<br>Evaluador(es): %s",
              as.character(Clave_X), Fecha_Txt, N_Puntos, Det_Pts, met_lbl,
              format(Prom_Org, big.mark = ","), format(Sum_Org, big.mark = ","), format(Sum_Mues, big.mark = ","), Var_Prev_Txt,
              format(BPeq, big.mark = ","), format(BGra, big.mark = ","),
              format(F1, big.mark = ","), format(F2, big.mark = ","),
              format(BCrem, big.mark = ","), format(BMad, big.mark = ","),
              Evaluadores
            )
          }
        )
      
      # Identificar fila anterior inmediata a la observada
      idx_obs <- which(df_grp$Es_Observado)
      idx_prev <- if (length(idx_obs) > 0 && idx_obs[1] > 1) idx_obs[1] - 1L else {
        if (!is.na(sem_ant_num)) which(df_grp$Semana_Num == sem_ant_num)[1] else NA_integer_
      }
      
      p <- plot_ly()
      
      # Línea principal histórica agrupada de la válvula
      p <- p %>% add_trace(
        data = df_grp,
        x = ~Clave_X,
        y = ~Prom_Org,
        type = "scatter",
        mode = "lines+markers",
        name = "Prom. Agrupado Válvula",
        line = list(color = "#1D4ED8", width = 2.8),
        marker = list(color = "#1D4ED8", size = 8, line = list(color = "#FFFFFF", width = 1.6)),
        text = ~Hover_Txt,
        hoverinfo = "text"
      )
      
      # Segmento de salto/caída entre evaluación anterior y evaluación observada
      if (!is.na(idx_prev) && length(idx_obs) > 0) {
        df_salto <- df_grp[c(idx_prev, idx_obs[1]), , drop = FALSE]
        p <- p %>% add_trace(
          data = df_salto,
          x = ~Clave_X,
          y = ~Prom_Org,
          type = "scatter",
          mode = "lines",
          name = "Variación Detectada",
          line = list(color = "#DC2626", width = 3, dash = "dash"),
          hoverinfo = "skip"
        )
        
        # Marcador de evaluación anterior (referencia)
        df_prev_pt <- df_grp[idx_prev, , drop = FALSE]
        p <- p %>% add_trace(
          data = df_prev_pt,
          x = ~Clave_X,
          y = ~Prom_Org,
          type = "scatter",
          mode = "markers",
          name = "Evaluación Anterior",
          marker = list(color = "#059669", size = 11.5, symbol = "diamond", line = list(color = "#FFFFFF", width = 2)),
          text = ~paste0("<b>EVALUACIÓN ANTERIOR (REFERENCIA)</b><br>", Hover_Txt),
          hoverinfo = "text"
        )
      }
      
      # Marcador de evaluación observada en rojo
      if (length(idx_obs) > 0) {
        df_obs_pt <- df_grp[idx_obs[1], , drop = FALSE]
        p <- p %>% add_trace(
          data = df_obs_pt,
          x = ~Clave_X,
          y = ~Prom_Org,
          type = "scatter",
          mode = "markers",
          name = "Mala Evaluación (Observada)",
          marker = list(color = "#DC2626", size = 14, symbol = "circle", line = list(color = "#FFFFFF", width = 2.5)),
          text = ~paste0("<b>MALA EVALUACIÓN OBSERVADA</b><br>", Hover_Txt),
          hoverinfo = "text"
        )
      }
      
      # Banda de tolerancia visual respecto al punto anterior
      shapes_list <- list()
      if (!is.na(idx_prev) && is.finite(df_grp$Prom_Org[idx_prev]) && df_grp$Prom_Org[idx_prev] > 0) {
        val_ant <- df_grp$Prom_Org[idx_prev]
        u_frac <- rv_audit$umbral_mala_eval / 100
        y_low  <- max(0, val_ant * (1 - u_frac))
        y_high <- val_ant / max(0.05, (1 - u_frac))
        shapes_list <- list(
          list(
            type = "rect", xref = "paper", x0 = 0, x1 = 1,
            yref = "y", y0 = y_low, y1 = y_high,
            fillcolor = "rgba(16, 185, 129, 0.08)",
            line = list(width = 0)
          ),
          list(
            type = "line", xref = "paper", x0 = 0, x1 = 1,
            yref = "y", y0 = val_ant, y1 = val_ant,
            line = list(color = "rgba(5, 150, 105, 0.55)", width = 1.5, dash = "dot")
          )
        )
      }
      
      return(
        p %>%
          layout(
            margin = list(l = 52, r = 18, t = 18, b = 46),
            paper_bgcolor = "#FFFFFF",
            plot_bgcolor = "#FFFFFF",
            hovermode = "closest",
            shapes = shapes_list,
            xaxis = list(
              title = list(text = "Semana de Evaluación (Agrupado M-T-V)", font = list(size = 11.5, color = "#64748B")),
              tickfont = list(size = 11, color = "#475569"),
              showgrid = FALSE,
              linecolor = "#E2E8F0"
            ),
            yaxis = list(
              title = list(text = paste0(met_lbl, " / Planta (Σ / Σ Muestra)"), font = list(size = 11.5, color = "#64748B")),
              tickfont = list(size = 11, color = "#475569"),
              gridcolor = "#F1F5F9",
              zeroline = TRUE,
              zerolinecolor = "#E2E8F0"
            ),
            legend = list(
              orientation = "h",
              x = 0, y = 1.13,
              font = list(size = 11.5, color = "#334155")
            )
          ) %>%
          plotly::config(displayModeBar = TRUE, displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"))
      )
    }
    
    # --------------------------------------------------------------------------
    # MODO ERROR DE DIGITACIÓN: Solo gráfico Total Órganos (P1 vs P2)
    # --------------------------------------------------------------------------
    pto_obs <- if ("Punto" %in% names(fila)) suppressWarnings(as.integer(fila$Punto[1])) else NA_integer_
    fec_obs <- if ("Fecha" %in% names(fila)) extraer_solo_fecha(fila$Fecha[1])[1] else as.Date(NA)
    sem_obs <- if (!is.na(fec_obs)) as.integer(lubridate::isoweek(fec_obs)) else NA_integer_
    anio_obs <- if (!is.na(fec_obs)) as.integer(lubridate::isoyear(fec_obs)) else NA_integer_
    
    df_x <- df_x %>%
      mutate(
        Es_Observado = (!is.na(pto_obs) & Punto == pto_obs) & (
          (!is.na(sem_obs) & !is.na(Semana_Num) & Semana_Num == sem_obs & (is.na(anio_obs) | Anio_Ord == anio_obs)) |
            (!is.na(fec_obs) & !is.na(Fecha_Date) & Fecha_Date == fec_obs)
        ),
        Hover_Txt = if (is_flores) {
          sprintf(
            "<b>%s (%s) • Punto %s</b><br>%s: <b>%s /pl</b> (%s / %s muestras)<br>Botones: %s | Flores: %s | Yemas: %s<br>Evaluador: %s",
            as.character(Clave_X), Fecha_Txt, ifelse(is.na(Punto), "-", Punto), met_lbl,
            format(round(Valor_Pl, 1), big.mark = ","),
            format(round(Valor_Raw, 1), big.mark = ","),
            format(Muestra, big.mark = ","),
            format(`Botones Florales`, big.mark = ","), format(Flores, big.mark = ","), format(`Yemas Hinchadas`, big.mark = ","),
            Nombres
          )
        } else {
          sprintf(
            "<b>%s (%s) • Punto %s</b><br>%s: <b>%s /pl</b> (%s / %s muestras)<br>B.Peq: %s | B.Gr: %s | F1: %s | F2: %s<br>Cremas: %s | Maduras: %s<br>Evaluador: %s",
            as.character(Clave_X), Fecha_Txt, ifelse(is.na(Punto), "-", Punto), met_lbl,
            format(round(Valor_Pl, 1), big.mark = ","),
            format(round(Valor_Raw, 1), big.mark = ","),
            format(Muestra, big.mark = ","),
            format(`Bayas Pequeñas`, big.mark = ","), format(`Bayas Grandes Verdes`, big.mark = ","),
            format(`Fase 1`, big.mark = ","), format(`Fase 2`, big.mark = ","),
            format(`Bayas Cremas`, big.mark = ","), format(`Bayas Maduras`, big.mark = ","),
            Nombres
          )
        }
      )
    
    p <- plot_ly()
    
    # Líneas por Punto (sin conectar brechas de semanas donde un punto no existió, ej. Punto 3 de S31 a S49)
    pal_ptos <- c("1" = "#0284C7", "2" = "#7C3AED", "3" = "#0D9488", "4" = "#EA580C")
    ptos_disp <- sort(unique(na.omit(df_x$Punto)))
    niveles_x <- levels(df_x$Clave_X)
    grid_x <- tibble(Clave_X = factor(niveles_x, levels = niveles_x))
    for (pt in ptos_disp) {
      sub_pt <- grid_x %>%
        left_join(df_x %>% filter(Punto == pt), by = "Clave_X")
      col_pt <- if (as.character(pt) %in% names(pal_ptos)) pal_ptos[[as.character(pt)]] else "#475569"
      p <- p %>% add_trace(
        data = sub_pt,
        x = ~Clave_X,
        y = ~Valor_Pl,
        type = "scatter",
        mode = "lines+markers",
        connectgaps = FALSE,
        name = paste0("Punto ", pt),
        line = list(color = col_pt, width = 2.6),
        marker = list(color = col_pt, size = 7.5, line = list(color = "#FFFFFF", width = 1.5)),
        text = ~Hover_Txt,
        hoverinfo = "text"
      )
    }
    
    # Segmento vertical de brecha entre todos los puntos (P1, P2, P3...) en la semana observada
    if (!is.na(sem_obs)) {
      df_sem_pts <- df_x %>%
        filter(Semana_Num == sem_obs, (is.na(anio_obs) | Anio_Ord == anio_obs), !is.na(Valor_Pl))
      if (nrow(df_sem_pts) >= 2) {
        df_brecha <- tibble(
          Clave_X = rep(df_sem_pts$Clave_X[1], 2),
          Valor_Pl = c(min(df_sem_pts$Valor_Pl, na.rm = TRUE), max(df_sem_pts$Valor_Pl, na.rm = TRUE))
        )
        p <- p %>% add_trace(
          data = df_brecha,
          x = ~Clave_X,
          y = ~Valor_Pl,
          type = "scatter",
          mode = "lines",
          name = if (nrow(df_sem_pts) > 2) "Brecha entre puntos" else "Brecha P1 vs P2",
          line = list(color = "#EF4444", width = 2.8, dash = "dot"),
          hoverinfo = "skip"
        )
      }
    }
    
    # Punto observado destacado en rojo
    df_obs_pt <- df_x %>% filter(Es_Observado)
    if (nrow(df_obs_pt) > 0) {
      p <- p %>% add_trace(
        data = df_obs_pt,
        x = ~Clave_X,
        y = ~Valor_Pl,
        type = "scatter",
        mode = "markers",
        name = "Registro Observado",
        marker = list(color = "#DC2626", size = 14, symbol = "circle", line = list(color = "#FFFFFF", width = 2.5)),
        text = ~paste0("<b>REGISTRO OBSERVADO</b><br>", Hover_Txt),
        hoverinfo = "text"
      )
    }
    
    p %>%
      layout(
        margin = list(l = 52, r = 18, t = 18, b = 46),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        hovermode = "closest",
        xaxis = list(
          title = list(text = "Semana de Evaluación", font = list(size = 11.5, color = "#64748B")),
          tickfont = list(size = 11, color = "#475569"),
          showgrid = FALSE,
          linecolor = "#E2E8F0"
        ),
        yaxis = list(
          title = list(text = paste0(met_lbl, " / Planta (P1 vs P2)"), font = list(size = 11.5, color = "#64748B")),
          tickfont = list(size = 11, color = "#475569"),
          gridcolor = "#F1F5F9",
          zeroline = TRUE,
          zerolinecolor = "#E2E8F0"
        ),
        legend = list(
          orientation = "h",
          x = 0, y = 1.12,
          font = list(size = 11.5, color = "#334155")
        )
      ) %>%
      plotly::config(displayModeBar = TRUE, displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"))
  })
  
  # Barra de guardado de edición inline: vive en el footer fijo del modal (junto a "Cerrar") para no perderse al hacer scroll
  ek_barra_guardado_footer <- function(es_mala_b = FALSE) {
    obs_opts <- if (es_mala_b) {
      c("Actualizado por mala evaluación", "Actualizado por error de digitación", "Corregido en validación de campo",
        "Error de transcripción de evaluador", "Error de muestra / conteo")
    } else {
      c("Actualizado por error de digitación", "Error de transcripción de evaluador", "Corregido en validación de campo",
        "Error de muestra / conteo", "Actualizado por mala evaluación")
    }
    tags$div(
      class = "ek-inline-save-bar",
      id    = "ek_inline_save_bar",
      style = "display: none;",
      tags$div(
        class = "ek-inline-save-left",
        tags$span(class = "ek-inline-dirty-pill", id = "ek_inline_dirty_count", "0 puntos modificados"),
        tags$select(
          id = "ek_inline_obs_select", class = "ek-inline-obs-select",
          lapply(obs_opts, function(o) tags$option(value = o, o))
        ),
        tags$input(type = "text", id = "ek_inline_obs_note", class = "ek-inline-obs-note", placeholder = "Nota opcional (qué ocurrió)...")
      ),
      tags$div(
        class = "ek-inline-save-actions",
        tags$button(type = "button", id = "ek_inline_discard_btn", class = "ek-btn-discard-inline", "Descartar"),
        tags$button(type = "button", id = "ek_inline_save_btn", class = "ek-btn-save-inline", "Guardar corrección")
      )
    )
  }
  
  output$ui_modal_dig_tabla_hist <- renderUI({
    serie <- rv_dig_modal$serie
    fila  <- rv_dig_modal$row
    modo_modal <- if (!is.null(rv_dig_modal$modo)) rv_dig_modal$modo else "digitacion"
    if (is.null(serie) || nrow(serie) == 0 || is.null(fila)) return(NULL)
    
    is_flores <- identical(rv_dig_modal$labor, "flores")
    cols_detalle <- if (is_flores) {
      intersect(c("Botones Florales", "Flores", "Yemas Hinchadas"), names(serie))
    } else {
      intersect(c("Bayas Pequeñas", "Bayas Grandes Verdes", "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras"), names(serie))
    }
    cols_en_total <- if (is_flores) c("Botones Florales", "Flores") else cols_detalle
    ya_edito <- isTRUE(rv_dig_modal$ya_edito_punto)
    
    crear_btn_validar_ok <- function(es_mala_b = FALSE) {
      ttl <- if (ya_edito) {
        "No disponible porque ya se editó un punto en esta válvula · Guarda la corrección con su observación"
      } else if (es_mala_b) {
        "Confirmar que el comportamiento es válido: retira esta válvula de Mala Evaluación y del conteo del evaluador"
      } else {
        "Confirmar que el comportamiento es válido: retira todos los puntos con error de Digitación y del conteo del evaluador"
      }
      btn_args <- list(
        inputId = "btn_validar_como_correcto_modal",
        label   = tagList(icon("check"), "Validar como correcto"),
        class   = "ek-btn-validate-ok is-inline",
        title   = ttl,
        `data-locked-edited` = if (ya_edito) "1" else "0"
      )
      if (ya_edito) btn_args$disabled <- "disabled"
      do.call(actionButton, btn_args)
    }
    
    crear_barra_guardado_inline <- function(es_mala_b = FALSE) NULL
    
    if (identical(modo_modal, "mala_eval")) {
      sem_txt_f <- if ("Semana" %in% names(fila)) as.character(fila$Semana[1]) else ""
      fec_obs   <- if ("Fecha" %in% names(fila)) extraer_solo_fecha(fila$Fecha[1])[1] else as.Date(NA)
      sem_obs   <- suppressWarnings(as.integer(gsub("[^0-9]+", "", sem_txt_f)))
      if (is.na(sem_obs) && !is.na(fec_obs)) sem_obs <- as.integer(lubridate::isoweek(fec_obs))
      sem_ant_txt <- if ("Sem. Ant." %in% names(fila)) as.character(fila$`Sem. Ant.`[1]) else ""
      sem_ant_num <- suppressWarnings(as.integer(gsub("[^0-9]+", "", sem_ant_txt)))
      
      # 1) Tabla editable directa de los puntos de la semana observada
      df_pts_obs <- serie %>%
        filter(
          (!is.na(sem_obs) & !is.na(Semana_Num) & Semana_Num == sem_obs) |
            (!is.na(fec_obs) & !is.na(Fecha_Date) & Fecha_Date == fec_obs)
        ) %>%
        arrange(Punto)
      
      headers_pts <- c(
        list(tags$th("Sem"), tags$th("Fecha"), tags$th("Pto"), tags$th("Evaluador")),
        lapply(cols_detalle, tags$th),
        list(tags$th("Total Plantas"), tags$th("Muestra"), tags$th("Total"), tags$th("Órg./Planta"))
      )
      
      rows_pts_html <- lapply(seq_len(nrow(df_pts_obs)), function(i) {
        r <- df_pts_obs[i, ]
        fec_iso_r <- if (!is.na(r$Fecha_Date)) format(r$Fecha_Date, "%Y-%m-%d") else ""
        row_key_r <- paste(as.integer(r$Semana_Num), as.integer(r$Punto), fec_iso_r, sep = "|")
        vals_inputs <- lapply(cols_detalle, function(cn) {
          v_orig <- suppressWarnings(as.numeric(r[[cn]]))
          if (is.na(v_orig)) v_orig <- 0
          tags$td(
            class = "num-cell ek-cell-editable",
            tags$input(
              type            = "number",
              min             = "0",
              step            = "1",
              class           = "ek-cell-input",
              value           = as.character(v_orig),
              `data-row-key`  = row_key_r,
              `data-col`      = cn,
              `data-orig`     = as.character(v_orig),
              `data-in-total` = if (cn %in% cols_en_total) "1" else "0"
            )
          )
        })
        m_orig <- suppressWarnings(as.numeric(r$Muestra))
        if (is.na(m_orig)) m_orig <- 0
        tags$tr(
          class           = "is-obs-row ek-inline-edit-row",
          `data-row-key`  = row_key_r,
          `data-edit-sem` = as.character(as.integer(r$Semana_Num)),
          `data-edit-pto` = as.character(as.integer(r$Punto)),
          `data-edit-fec` = fec_iso_r,
          tags$td(paste0("S", r$Semana_Num)),
          tags$td(if (!is.na(r$Fecha_Date)) format(r$Fecha_Date, "%d/%m/%Y") else "-"),
          tags$td(tags$span(class = paste0("dig-pto-chip pto-", r$Punto), paste0("P", r$Punto))),
          tags$td(class = "eval-cell", r$Nombres),
          vals_inputs,
          tags$td(class = "num-cell", if ("Total_Plantas" %in% names(r) && !is.na(r$Total_Plantas) && r$Total_Plantas > 0) format(round(r$Total_Plantas, 0), big.mark = ",") else "—"),
          tags$td(
            class = "num-cell ek-cell-editable",
            tags$input(
              type              = "number",
              min               = "1",
              step              = "1",
              class             = "ek-cell-input is-muestra",
              value             = as.character(m_orig),
              `data-row-key`    = row_key_r,
              `data-col`        = "Muestra",
              `data-orig`       = as.character(m_orig),
              `data-is-muestra` = "1"
            )
          ),
          tags$td(class = "num-cell", `data-live-total` = "1", format(round(r$Total_Organos, 1), big.mark = ",")),
          tags$td(class = "num-cell total-cell", `data-live-orgpl` = "1", format(round(r$Organos_Planta, 1), big.mark = ","))
        )
      })
      
      # 2) Historial semanal agrupado (solo lectura para referencia)
      df_grp_tbl <- serie %>%
        mutate(Anio_Ord = if ("Anio_Num" %in% names(.)) Anio_Num else ifelse(!is.na(Fecha_Date), as.integer(lubridate::isoyear(Fecha_Date)), 2026L)) %>%
        group_by(Anio_Ord, Semana_Num) %>%
        summarise(
          Fecha_Date = if (any(!is.na(Fecha_Date))) max(Fecha_Date, na.rm = TRUE) else as.Date(NA),
          Det_Pts    = {
            ps <- sort(unique(na.omit(Punto)))
            if (length(ps) > 0) paste0("P", ps, collapse = ", ") else "-"
          },
          Nombres    = {
            ns <- unique(trimws(Nombres[nzchar(trimws(Nombres))]))
            if (length(ns) > 0) paste(ns, collapse = " / ") else "-"
          },
          Plantas_Tot   = if ("Total_Plantas" %in% names(.)) sum(Total_Plantas[!is.na(Total_Plantas) & Total_Plantas > 0], na.rm = TRUE) else 0,
          Muestra_Tot   = sum(Muestra[!is.na(Muestra) & Muestra > 0], na.rm = TRUE),
          across(all_of(cols_detalle), ~ ifelse(Muestra_Tot > 0, round(sum(.x, na.rm = TRUE) / Muestra_Tot, 1), round(mean(.x, na.rm = TRUE), 1))),
          Total_Organos = ifelse(Muestra_Tot > 0, round(sum(Total_Organos, na.rm = TRUE) / Muestra_Tot, 1), round(mean(Total_Organos, na.rm = TRUE), 1)),
          .groups = "drop"
        ) %>%
        arrange(Anio_Ord, Semana_Num) %>%
        mutate(
          Prev_Tot = lag(Total_Organos),
          Var_Ant  = ifelse(
            !is.na(Prev_Tot) & Prev_Tot > 0,
            sprintf("%+.1f%%", ((Total_Organos - Prev_Tot) / Prev_Tot) * 100),
            "-"
          )
        ) %>%
        arrange(desc(Anio_Ord), desc(Semana_Num)) %>%
        head(8)
      
      headers_hist <- c("Sem", "Fecha", "Puntos", "Evaluador(es)", paste0(cols_detalle, " /pl"), "Total Plantas", "Σ Muestra", "Órg./Planta", "Var. vs Ant.")
      rows_hist_html <- lapply(seq_len(nrow(df_grp_tbl)), function(i) {
        r <- df_grp_tbl[i, ]
        es_obs  <- !is.na(sem_obs) && !is.na(r$Semana_Num) && r$Semana_Num == sem_obs
        es_prev <- !es_obs && !is.na(sem_ant_num) && !is.na(r$Semana_Num) && r$Semana_Num == sem_ant_num
        row_cls <- paste(c(if (es_obs) "is-obs-row", if (es_prev) "is-prev-row"), collapse = " ")
        vals_det <- lapply(cols_detalle, function(cn) tags$td(class = "num-cell", format(r[[cn]], big.mark = ",")))
        tags$tr(
          class = row_cls,
          tags$td(paste0("S", r$Semana_Num)),
          tags$td(if (!is.na(r$Fecha_Date)) format(r$Fecha_Date, "%d/%m/%Y") else "-"),
          tags$td(r$Det_Pts),
          tags$td(class = "eval-cell", r$Nombres),
          vals_det,
          tags$td(class = "num-cell", if (!is.na(r$Plantas_Tot) && r$Plantas_Tot > 0) format(round(r$Plantas_Tot, 0), big.mark = ",") else "—"),
          tags$td(class = "num-cell", format(r$Muestra_Tot, big.mark = ",")),
          tags$td(class = "num-cell total-cell", format(round(r$Total_Organos, 1), big.mark = ",")),
          tags$td(class = "num-cell", r$Var_Ant)
        )
      })
      
      return(
        tagList(
          tags$div(
            class = "dig-modal-mini-wrap",
            tags$div(
              class = "ek-hist-mini-header",
              tags$div(
                style = "display: flex; align-items: center; gap: 8px; flex-wrap: wrap;",
                tags$div(class = "dig-modal-mini-title", sprintf("Puntos de la semana observada (S%s) · Celdas editables", ifelse(is.na(sem_obs), "-", as.character(sem_obs))))
              ),
              tags$div(
                style = "display: flex; align-items: center; gap: 8px;",
                crear_btn_validar_ok(es_mala_b = TRUE)
              )
            ),
            tags$div(
              class = "dig-modal-mini-scroll",
              tags$table(
                class = "dig-modal-mini-table ek-inline-grid-table",
                tags$thead(tags$tr(headers_pts)),
                tags$tbody(rows_pts_html)
              )
            ),
            crear_barra_guardado_inline(es_mala_b = TRUE)
          ),
          tags$div(
            class = "dig-modal-mini-wrap",
            style = "margin-top: 10px;",
            tags$div(
              class = "ek-hist-mini-header",
              tags$div(class = "dig-modal-mini-title", "Historial semanal agrupado de la válvula (verde: sem. anterior · rojo: sem. observada)"),
              tags$span(class = "ek-hist-mini-hint", "Referencia histórica")
            ),
            tags$div(
              class = "dig-modal-mini-scroll",
              tags$table(
                class = "dig-modal-mini-table",
                tags$thead(tags$tr(lapply(headers_hist, tags$th))),
                tags$tbody(rows_hist_html)
              )
            )
          )
        )
      )
    }
    
    pto_obs <- if ("Punto" %in% names(fila)) suppressWarnings(as.integer(fila$Punto[1])) else NA_integer_
    ptos_err_set <- if (!is.null(rv_dig_modal$ptos_error_vec) && length(rv_dig_modal$ptos_error_vec) > 0) rv_dig_modal$ptos_error_vec else na.omit(pto_obs)
    pto_err_map  <- if (!is.null(rv_dig_modal$pto_err_map)) rv_dig_modal$pto_err_map else list()
    fec_obs <- if ("Fecha" %in% names(fila)) extraer_solo_fecha(fila$Fecha[1])[1] else as.Date(NA)
    sem_obs <- if (!is.na(fec_obs)) as.integer(lubridate::isoweek(fec_obs)) else NA_integer_
    
    # Detectar qué variable(s)/estadio(s) generaron el error para resaltar encabezado y celda exacta por punto
    err_txt_cur <- if (!is.null(rv_dig_modal$detalle_error_orig)) as.character(rv_dig_modal$detalle_error_orig) else ""
    vars_error_cols <- cols_detalle[vapply(cols_detalle, function(cn) grepl(cn, err_txt_cur, ignore.case = TRUE), logical(1))]
    err_en_total <- grepl("TOTAL [ÓO]RGANOS", err_txt_cur, ignore.case = TRUE)
    
    df_rec <- serie %>%
      arrange(desc(Fecha_Date), desc(Semana_Num), Punto) %>%
      head(12)
    
    headers_th <- c(
      list(tags$th("Sem"), tags$th("Fecha"), tags$th("Pto"), tags$th("Evaluador")),
      lapply(cols_detalle, function(cn) {
        if (cn %in% vars_error_cols) {
          tags$th(class = "ek-err-col-head", tags$span(class = "ek-err-col-dot"), cn)
        } else {
          tags$th(cn)
        }
      }),
      list(
        tags$th("Total Plantas"),
        tags$th("Muestra"),
        if (err_en_total) tags$th(class = "ek-err-col-head", tags$span(class = "ek-err-col-dot"), "Total") else tags$th("Total"),
        tags$th("Órg./Planta")
      )
    )
    
    rows_html <- lapply(seq_len(nrow(df_rec)), function(i) {
      r <- df_rec[i, ]
      es_misma_sem <- (!is.na(sem_obs) && !is.na(r$Semana_Num) && r$Semana_Num == sem_obs) ||
        (!is.na(fec_obs) && !is.na(r$Fecha_Date) && r$Fecha_Date == fec_obs)
      pto_r_int <- suppressWarnings(as.integer(r$Punto))
      es_pto_err <- es_misma_sem && !is.na(pto_r_int) && (pto_r_int %in% ptos_err_set)
      err_txt_pto <- if (es_pto_err && as.character(pto_r_int) %in% names(pto_err_map)) pto_err_map[[as.character(pto_r_int)]] else if (es_pto_err) err_txt_cur else ""
      fec_iso_r <- if (!is.na(r$Fecha_Date)) format(r$Fecha_Date, "%Y-%m-%d") else ""
      row_key_r <- paste(as.integer(r$Semana_Num), as.integer(r$Punto), fec_iso_r, sep = "|")
      cls_r <- paste(c(if (es_misma_sem) "ek-inline-edit-row", if (es_pto_err) "is-obs-row"), collapse = " ")
      
      vals_det <- lapply(cols_detalle, function(cn) {
        es_col_err_global <- cn %in% vars_error_cols
        es_col_err_pto    <- es_pto_err && grepl(cn, err_txt_pto, ignore.case = TRUE)
        td_cls <- paste(c(
          "num-cell",
          if (es_misma_sem) "ek-cell-editable",
          if (es_col_err_pto) "ek-err-cell-focus" else if (es_col_err_global && es_misma_sem) "ek-err-cell-peer"
        ), collapse = " ")
        if (es_misma_sem) {
          v_orig <- suppressWarnings(as.numeric(r[[cn]]))
          if (is.na(v_orig)) v_orig <- 0
          tags$td(
            class = td_cls,
            tags$input(
              type            = "number",
              min             = "0",
              step            = "1",
              class           = "ek-cell-input",
              value           = as.character(v_orig),
              `data-row-key`  = row_key_r,
              `data-col`      = cn,
              `data-orig`     = as.character(v_orig),
              `data-in-total` = if (cn %in% cols_en_total) "1" else "0"
            )
          )
        } else {
          tags$td(class = td_cls, format(r[[cn]], big.mark = ","))
        }
      })
      
      m_orig <- suppressWarnings(as.numeric(r$Muestra))
      if (is.na(m_orig)) m_orig <- 0
      td_muestra <- if (es_misma_sem) {
        tags$td(
          class = "num-cell ek-cell-editable",
          tags$input(
            type              = "number",
            min               = "1",
            step              = "1",
            class             = "ek-cell-input is-muestra",
            value             = as.character(m_orig),
            `data-row-key`    = row_key_r,
            `data-col`        = "Muestra",
            `data-orig`       = as.character(m_orig),
            `data-is-muestra` = "1"
          )
        )
      } else {
        tags$td(class = "num-cell", format(r$Muestra, big.mark = ","))
      }
      
      tot_cls <- if (es_pto_err && grepl("TOTAL [ÓO]RGANOS", err_txt_pto, ignore.case = TRUE)) "num-cell ek-err-cell-focus" else "num-cell"
      tags$tr(
        class           = cls_r,
        `data-row-key`  = row_key_r,
        `data-edit-sem` = as.character(as.integer(r$Semana_Num)),
        `data-edit-pto` = as.character(as.integer(r$Punto)),
        `data-edit-fec` = fec_iso_r,
        tags$td(paste0("S", r$Semana_Num)),
        tags$td(if (!is.na(r$Fecha_Date)) format(r$Fecha_Date, "%d/%m/%Y") else "-"),
        tags$td(tags$span(class = paste0("dig-pto-chip pto-", r$Punto), paste0("P", r$Punto))),
        tags$td(class = "eval-cell", r$Nombres),
        vals_det,
        tags$td(class = "num-cell", if ("Total_Plantas" %in% names(r) && !is.na(r$Total_Plantas) && r$Total_Plantas > 0) format(round(r$Total_Plantas, 0), big.mark = ",") else "—"),
        td_muestra,
        tags$td(class = tot_cls, `data-live-total` = if (es_misma_sem) "1" else NULL, format(round(r$Total_Organos, 1), big.mark = ",")),
        tags$td(class = "num-cell total-cell", `data-live-orgpl` = if (es_misma_sem) "1" else NULL, format(round(r$Organos_Planta, 1), big.mark = ","))
      )
    })
    
    vars_pill_lbl <- c(vars_error_cols, if (err_en_total) "Total Órganos" else character(0))
    
    tags$div(
      class = "dig-modal-mini-wrap",
      tags$div(
        class = "ek-hist-mini-header",
        tags$div(
          style = "display: flex; align-items: center; gap: 8px; flex-wrap: wrap;",
          tags$div(class = "dig-modal-mini-title", "Registros recientes de la válvula por punto"),
          if (length(vars_pill_lbl) > 0) {
            tags$span(
              class = "ek-err-var-pill",
              tags$span(class = "ek-err-col-dot"),
              paste0("Variable con error: ", paste(vars_pill_lbl, collapse = " · "))
            )
          }
        ),
        tags$div(
          style = "display: flex; align-items: center; gap: 10px;",
          tags$span(class = "ek-hist-mini-hint", "Edita directo en las celdas"),
          crear_btn_validar_ok(es_mala_b = FALSE)
        )
      ),
      tags$div(
        class = "dig-modal-mini-scroll",
        tags$table(
          class = "dig-modal-mini-table ek-inline-grid-table",
          tags$thead(tags$tr(headers_th)),
          tags$tbody(rows_html)
        )
      ),
      crear_barra_guardado_inline(es_mala_b = FALSE)
    )
  })
  
  observeEvent(input$click_modal_dig_hist_row, {
    raw_ev <- input$click_modal_dig_hist_row
    req(!is.null(raw_ev), !is.null(rv_dig_modal$row))
    tryCatch({
      if (is.character(raw_ev)) {
        parts  <- strsplit(raw_ev[1], "|", fixed = TRUE)[[1]]
        sem_ev <- suppressWarnings(as.integer(if (length(parts) >= 1) parts[1] else NA))
        pto_ev <- suppressWarnings(as.integer(if (length(parts) >= 2) parts[2] else NA))
        fec_tx <- if (length(parts) >= 3) trimws(parts[3]) else ""
      } else {
        sem_ev <- suppressWarnings(as.integer(raw_ev$sem))
        pto_ev <- suppressWarnings(as.integer(raw_ev$pto))
        fec_tx <- if (!is.null(raw_ev$fecha)) trimws(as.character(raw_ev$fecha)) else ""
      }
      fec_ev <- if (nzchar(fec_tx)) suppressWarnings(as.Date(fec_tx)) else as.Date(NA)
      row_key <- paste(sem_ev, pto_ev, if (!is.na(fec_ev)) format(fec_ev, "%Y-%m-%d") else "", sep = "|")
      
      # Toggle: si vuelve a hacer clic en la misma fila, cerrar el editor inline
      if (!is.null(rv_dig_modal$edit_row_key) && identical(rv_dig_modal$edit_row_key, row_key)) {
        rv_dig_modal$edit_row_key  <- NULL
        rv_dig_modal$edit_row_lbl  <- ""
        rv_dig_modal$filas_edicion <- NULL
        return()
      }
      
      fila <- rv_dig_modal$row
      mod_val <- if ("Modulo" %in% names(fila)) as.character(fila$Modulo[1]) else ""
      tur_val <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
      vlv_val <- if ("Valvula" %in% names(fila)) as.character(fila$Valvula[1]) else ""
      var_val <- if ("VARIEDAD" %in% names(fila)) as.character(fila$VARIEDAD[1]) else ""
      
      filas_sel <- obtener_filas_bd_valvula(
        df_bd            = datos_bd_completa(),
        modulo_sel       = mod_val,
        turno_sel        = tur_val,
        valvula_sel      = vlv_val,
        variedad_sel     = var_val,
        labor_tipo       = rv_dig_modal$labor,
        sem_num          = sem_ev,
        fecha_d          = fec_ev,
        punto_sel        = pto_ev,
        solo_fila_exacta = TRUE
      )
      
      if (is.null(filas_sel) || nrow(filas_sel) == 0) {
        session$sendCustomMessage("showSonnerToast", list(
          type = "info",
          title = sprintf("Punto %s (Sem %s) solo lectura", pto_ev, sem_ev),
          description = "Este registro histórico no pertenece a la semana editable activa."
        ))
        return()
      }
      
      rv_dig_modal$filas_edicion <- filas_sel[1, , drop = FALSE]
      rv_dig_modal$edit_row_key  <- row_key
      rv_dig_modal$edit_row_lbl  <- sprintf(
        "Punto %d · Sem %d%s",
        pto_ev, sem_ev,
        if (!is.na(fec_ev)) paste0(" · ", format(fec_ev, "%d/%m/%Y")) else ""
      )
    }, error = function(e) {
      session$sendCustomMessage("showSonnerToast", list(
        type = "error",
        title = "No se pudo abrir el editor",
        description = as.character(e$message)
      ))
    })
  })
  
  observeEvent(input$click_modal_mala_hist_row, {
    raw_ev <- input$click_modal_mala_hist_row
    req(!is.null(raw_ev), !is.null(rv_dig_modal$row))
    tryCatch({
      if (is.character(raw_ev)) {
        parts  <- strsplit(raw_ev[1], "|", fixed = TRUE)[[1]]
        sem_ev <- suppressWarnings(as.integer(if (length(parts) >= 1) parts[1] else NA))
        fec_tx <- if (length(parts) >= 2) trimws(parts[2]) else ""
      } else {
        sem_ev <- suppressWarnings(as.integer(raw_ev$sem))
        fec_tx <- if (!is.null(raw_ev$fecha)) trimws(as.character(raw_ev$fecha)) else ""
      }
      fec_ev <- if (nzchar(fec_tx)) suppressWarnings(as.Date(fec_tx)) else as.Date(NA)
      row_key <- paste("mala", sem_ev, if (!is.na(fec_ev)) format(fec_ev, "%Y-%m-%d") else "", sep = "|")
      
      if (!is.null(rv_dig_modal$edit_row_key) && identical(rv_dig_modal$edit_row_key, row_key)) {
        rv_dig_modal$edit_row_key  <- NULL
        rv_dig_modal$edit_row_lbl  <- ""
        rv_dig_modal$filas_edicion <- NULL
        return()
      }
      
      fila <- rv_dig_modal$row
      mod_val <- if ("Modulo" %in% names(fila)) as.character(fila$Modulo[1]) else ""
      tur_val <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
      vlv_val <- if ("Valvula" %in% names(fila)) as.character(fila$Valvula[1]) else ""
      var_val <- if ("VARIEDAD" %in% names(fila)) as.character(fila$VARIEDAD[1]) else ""
      
      filas_sel <- obtener_filas_bd_valvula(
        df_bd            = datos_bd_completa(),
        modulo_sel       = mod_val,
        turno_sel        = tur_val,
        valvula_sel      = vlv_val,
        variedad_sel     = var_val,
        labor_tipo       = rv_dig_modal$labor,
        sem_num          = sem_ev,
        fecha_d          = fec_ev,
        solo_fila_exacta = FALSE
      )
      
      if (is.null(filas_sel) || nrow(filas_sel) == 0) {
        session$sendCustomMessage("showSonnerToast", list(
          type = "info",
          title = sprintf("Semana %s solo lectura", sem_ev),
          description = "Los registros de esa semana no pertenecen a la semana editable activa."
        ))
        return()
      }
      
      rv_dig_modal$filas_edicion <- filas_sel
      rv_dig_modal$edit_row_key  <- row_key
      rv_dig_modal$edit_row_lbl  <- sprintf(
        "Sem %d (%d punto%s)%s",
        sem_ev, nrow(filas_sel), if (nrow(filas_sel) == 1L) "" else "s",
        if (!is.na(fec_ev)) paste0(" · ", format(fec_ev, "%d/%m/%Y")) else ""
      )
    }, error = function(e) {
      session$sendCustomMessage("showSonnerToast", list(
        type = "error",
        title = "No se pudo abrir el editor",
        description = as.character(e$message)
      ))
    })
  })
  
  observeEvent(input$btn_cerrar_editor_inline_dig, {
    rv_dig_modal$edit_row_key  <- NULL
    rv_dig_modal$edit_row_lbl  <- ""
    rv_dig_modal$filas_edicion <- NULL
  })
  
  output$ui_modal_dig_editor_inline <- renderUI({
    req(!is.null(rv_dig_modal$edit_row_key), !is.null(rv_dig_modal$filas_edicion), nrow(rv_dig_modal$filas_edicion) > 0)
    is_flores <- identical(rv_dig_modal$labor, "flores")
    es_mala   <- identical(rv_dig_modal$modo, "mala_eval")
    tags$div(
      class = "ek-inline-edit-drawer",
      tags$div(
        class = "ek-inline-edit-drawer-head",
        tags$div(
          class = "ek-inline-edit-drawer-title",
          tags$span(class = "ek-inline-edit-dot"),
          tags$span(paste0("Editando ", rv_dig_modal$edit_row_lbl))
        ),
        actionButton("btn_cerrar_editor_inline_dig", label = "Cerrar editor", class = "ek-btn-close-inline")
      ),
      construir_panel_edicion_modal(
        filas_bd                  = rv_dig_modal$filas_edicion,
        is_flores                 = is_flores,
        categoria_err             = if (es_mala) "Mala Evaluación" else "Error de Digitación",
        obs_choices               = if (es_mala) {
          c("Actualizado por mala evaluación", "Mala evaluación", "Actualizado por error de digitación", "Error de digitación")
        } else {
          c("Actualizado por error de digitación", "Error de digitación", "Actualizado por mala evaluación")
        },
        obs_default               = if (es_mala) "Actualizado por mala evaluación" else "Actualizado por error de digitación",
        permitir_editar_ubicacion = FALSE,
        permitir_eliminar         = FALSE
      ),
      tags$script(HTML(
        "setTimeout(function(){ var el = document.querySelector('#shiny-modal-wrapper .ek-inline-edit-drawer'); if(el && el.scrollIntoView){ el.scrollIntoView({behavior:'smooth', block:'nearest'}); } }, 60);"
      ))
    )
  })
  outputOptions(output, "ui_modal_dig_editor_inline", suspendWhenHidden = FALSE)
  
  render_dt_resumen_errores_ek <- function(df) {
    idx_err <- which(names(df) == "Error Detectado") - 1L
    col_defs <- if (length(idx_err) == 1L) {
      list(list(
        targets = idx_err,
        render = DT::JS(
          "function(data, type, row, meta) {",
          "  if (type === 'display' && data && data.length > 52) {",
          "    var esc = String(data).replace(/\"/g, '&quot;');",
          "    return '<span title=\"' + esc + '\" style=\"cursor:help;\">' + data.substr(0, 52) + '…</span>';",
          "  }",
          "  return data;",
          "}"
        )
      ))
    } else NULL
    
    dt <- datatable(
      df,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        columnDefs = col_defs,
        dom = "<'dt-top-bar'<'dt-top-left'l><'dt-top-right'f>>rt<'dt-bottom-bar'<'dt-bottom-left'i><'dt-bottom-right'p>>",
        language = list(
          search = "Buscar:",
          searchPlaceholder = "Filtrar por evaluador, válvula, error...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          infoEmpty = "Sin errores registrados",
          zeroRecords = "Sin coincidencias",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
    if ("Ubicación" %in% names(df)) {
      dt <- dt %>% formatStyle("Ubicación", fontWeight = "600", color = "#09090B", whiteSpace = "nowrap")
    }
    if ("Estado" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Estado",
        backgroundColor = styleEqual(c("Corregido", "Parcial", "Detectado", "Eliminado"), c("#ECFDF5", "#EFF6FF", "#FFFBEB", "#FEF2F2")),
        color           = styleEqual(c("Corregido", "Parcial", "Detectado", "Eliminado"), c("#047857", "#1D4ED8", "#B45309", "#B91C1C")),
        fontWeight      = "600"
      )
    }
    dt
  }
  
  # 2C. Sub-pestaña Fase 2: Resumen de Errores y Cambios (SOLO Digitación, Mala Evaluación y Duplicidad)
  output$tabla_audit_resumen_errores <- renderDT({
    df <- datos_resumen_errores_f2_display()
    req(df)
    render_dt_resumen_errores_ek(df)
  }, server = FALSE)
  
  # Sub-pestaña Fase 1: Resumen de Errores de Fase 1
  output$tabla_val_resumen_f1 <- renderDT({
    df <- datos_resumen_errores_f1_display()
    req(df)
    render_dt_resumen_errores_ek(df)
  }, server = FALSE)
  
  mostrar_modal_detalle_error_ek <- function(r) {
    req(!is.null(r), nrow(r) >= 1)
    
    # Helper: acortar nombre a "Un Nombre Un Apellido" (ignorando conectores como DE, DEL, LA...)
    acortar_nom_ek <- function(s) {
      s <- trimws(gsub("\\s+", " ", as.character(s)))
      if (is.na(s) || !nzchar(s)) return("")
      conectores <- c("DE", "DEL", "LA", "LAS", "LOS", "SAN", "SANTA", "Y", "VDA")
      toks <- strsplit(s, " ", fixed = TRUE)[[1]]
      toks_clean <- toks[!(toupper(toks) %in% conectores)]
      if (length(toks_clean) == 0L) toks_clean <- toks
      n <- length(toks_clean)
      if (n <= 2L) return(paste(toks_clean, collapse = " "))
      if (n == 3L) return(paste(toks_clean[1], toks_clean[2]))
      paste(toks_clean[1], toks_clean[n - 1L])
    }
    
    # Catálogo DNI -> Nombre para enriquecer DNIs
    dni_map <- character(0)
    tryCatch({
      md <- isolate(rv_master_dni())
      if (!is.null(md) && is.data.frame(md) && all(c("DNI", "Nombre_Completo") %in% names(md))) {
        dk <- sub("\\.0+$", "", trimws(as.character(md$DNI)))
        nv <- trimws(as.character(md$Nombre_Completo))
        ok <- nzchar(dk) & !is.na(nv) & nzchar(nv) & (nv != dk)
        if (any(ok)) dni_map[dk[ok]] <- nv[ok]
      }
      hc <- isolate(rv_conteo_hist$data)
      if (!is.null(hc) && is.data.frame(hc) && nrow(hc) > 0) {
        hc_d <- intersect(c("DNI", "dni"), names(hc))[1]
        hc_n <- intersect(c("Nombres", "Evaluador", "Nombre"), names(hc))[1]
        if (!is.na(hc_d) && !is.na(hc_n)) {
          dk <- sub("\\.0+$", "", trimws(as.character(hc[[hc_d]])))
          nv <- trimws(as.character(hc[[hc_n]]))
          ok <- nzchar(dk) & !is.na(nv) & nzchar(nv) & (nv != dk) & !(dk %in% names(dni_map))
          if (any(ok)) {
            iu <- !duplicated(dk[ok])
            dni_map[dk[ok][iu]] <- nv[ok][iu]
          }
        }
      }
    }, error = function(e) NULL)
    
    fmt_persona_ek <- function(dni_in, nom_in = "") {
      d0 <- sub("\\.0+$", "", trimws(as.character(dni_in)))
      d0 <- if (is.na(d0) || d0 %in% c("", "-", "NA")) "" else d0
      n0 <- trimws(as.character(nom_in))
      n0 <- if (is.na(n0) || n0 %in% c("", "-", "NA") || n0 == d0) "" else n0
      if (nzchar(d0) && !nzchar(n0) && d0 %in% names(dni_map)) {
        n0 <- unname(dni_map[d0])
      }
      if (nzchar(d0) && nzchar(n0)) {
        paste0(d0, " - ", acortar_nom_ek(n0))
      } else if (nzchar(d0)) {
        paste0(d0, " - No registrado")
      } else if (nzchar(n0)) {
        acortar_nom_ek(n0)
      } else {
        "—"
      }
    }
    
    # Parser compatible con formato nuevo ("Botones: 162 | Flores: 82 | ...") y formato previo
    parsear_valores_resumen <- function(txt) {
      s <- trimws(as.character(txt))
      if (is.na(s) || !nzchar(s) || s %in% c("-", "NA", "Registro eliminado en auditoría")) {
        return(tibble(Campo = character(0), Valor = character(0)))
      }
      mapa_nombres <- c(
        "Bot" = "Botones Florales", "Botones" = "Botones Florales",
        "Flo" = "Flores",           "Flores"  = "Flores",
        "Yem" = "Yemas Hinchadas",  "Yemas"   = "Yemas Hinchadas",
        "BPeq" = "Bayas Pequeñas",  "B.Peq"   = "Bayas Pequeñas",
        "BGr"  = "Bayas Gr. Verdes","B.Gr"    = "Bayas Gr. Verdes",
        "F1"   = "Fase 1",          "F2"      = "Fase 2",
        "Crem" = "Bayas Cremas",    "Cremas"  = "Bayas Cremas",
        "Mad"  = "Bayas Maduras",   "Maduras" = "Bayas Maduras",
        "Cos"  = "Bayas Cosechables","Cosech" = "Bayas Cosechables",
        "Pl"   = "Total Plantas",   "Plantas" = "Total Plantas",
        "Mues" = "Muestra",         "Muestra" = "Muestra",
        "Total" = "Total Órganos"
      )
      s_clean <- gsub("\\s*órg\\.?", "", s)
      s_clean <- gsub("[()]", "|", s_clean)
      partes  <- trimws(unlist(strsplit(s_clean, "[|,]", perl = TRUE)))
      partes  <- partes[grepl(":", partes, fixed = TRUE)]
      if (length(partes) == 0) return(tibble(Campo = character(0), Valor = character(0)))
      k_vec <- character(length(partes))
      v_vec <- character(length(partes))
      for (i in seq_along(partes)) {
        kv <- strsplit(partes[i], ":", fixed = TRUE)[[1]]
        k0 <- trimws(kv[1])
        v0 <- trimws(paste(kv[-1], collapse = ":"))
        k_vec[i] <- if (k0 %in% names(mapa_nombres)) unname(mapa_nombres[k0]) else k0
        v_vec[i] <- v0
      }
      tibble(Campo = k_vec, Valor = v_vec) %>% distinct(Campo, .keep_all = TRUE)
    }
    
    kv_row <- function(k, v, tone = NULL) {
      v_cls <- paste(c("ek-test-meta-val", if (!is.null(tone)) paste0("is-", tone)), collapse = " ")
      tags$div(
        class = "ek-test-meta-row",
        tags$div(class = "ek-test-meta-key", tags$span(k)),
        tags$div(class = v_cls, style = "font-size: 12.5px; font-weight: 500; color: #09090B;", v)
      )
    }
    
    val_orig_txt <- as.character(r$Valores_Originales[1])
    val_corr_txt <- as.character(r$Valores_Corregidos[1])
    obs_txt      <- trimws(as.character(r$Observacion_Datos[1]))
    det_txt      <- trimws(as.character(r$Detalle_Error_Original[1]))
    cat_txt      <- trimws(as.character(r$Categoria_Error[1]))
    est_raw      <- trimws(as.character(r$Estado_Error[1]))
    fec_d        <- extraer_solo_fecha(r$Fecha[1])
    fec_lbl      <- if (!is.na(fec_d)) format(fec_d, "%d/%m/%Y") else as.character(r$Fecha[1])
    
    ptos_grp <- sort(unique(na.omit(suppressWarnings(as.integer(r$Punto)))))
    labs_grp <- unique(trimws(as.character(r$Labor)))
    labs_grp <- labs_grp[nzchar(labs_grp)]
    n_flo    <- sum(grepl("flor", as.character(r$Labor), ignore.case = TRUE))
    n_fas    <- sum(grepl("fase", as.character(r$Labor), ignore.case = TRUE))
    lab_pill_txt <- if (length(labs_grp) > 1L) paste(gsub("Conteo de ", "", labs_grp, ignore.case = TRUE), collapse = " + ") else as.character(r$Labor[1])
    is_flores_r  <- grepl("flores", as.character(r$Labor[1]), ignore.case = TRUE)
    
    alcance_txt <- {
      pt_s <- if (length(ptos_grp) > 0) paste0("P", ptos_grp, collapse = ", ") else "Todos"
      lb_parts <- c(
        if (n_flo > 0) sprintf("Flores (%d)", n_flo) else NULL,
        if (n_fas > 0) sprintf("Fases (%d)", n_fas) else NULL
      )
      sprintf("%d %s (%s)%s",
              nrow(r),
              if (nrow(r) == 1L) "registro" else "registros",
              pt_s,
              if (length(lb_parts) > 0) paste0(" · ", paste(lb_parts, collapse = " + ")) else "")
    }
    
    es_mala_prog   <- grepl("mala programaci|no asignad", cat_txt, ignore.case = TRUE)
    es_fuera_fecha <- grepl("fuera de fecha", cat_txt, ignore.case = TRUE)
    es_eliminado   <- grepl("elimin", obs_txt, ignore.case = TRUE) || grepl("elimin", val_corr_txt, ignore.case = TRUE)
    es_corregido   <- !es_eliminado && grepl("correg", est_raw, ignore.case = TRUE) &&
      !is.na(val_corr_txt) && nzchar(trimws(val_corr_txt)) && trimws(val_corr_txt) != "-"
    
    estado_pill_cls <- if (es_eliminado) "is-del" else if (es_corregido) "is-ok" else if (es_mala_prog) "is-muted" else "is-pend"
    estado_pill_txt <- if (es_eliminado) "Eliminado" else if (es_corregido) "Corregido" else if (es_mala_prog) "Reportado al Líder" else if (es_fuera_fecha) "Fuera de horario" else "Detectado"
    
    # Construir bloque principal estructurado según tipo de incidencia
    if (es_mala_prog) {
      # Extraer Programado (DNI) y Quien Evaluó (Nombre + DNI) desde Detalle_Error_Original / Valores_Originales
      m_prog <- regmatches(det_txt, regexec("DNI\\s*([0-9]{6,10})", det_txt))[[1]]
      dni_prog <- if (length(m_prog) >= 2) m_prog[2] else {
        m_vo <- regmatches(val_orig_txt, regexec("([0-9]{6,10})", val_orig_txt))[[1]]
        if (length(m_vo) >= 2) m_vo[2] else ""
      }
      m_eval <- regmatches(det_txt, regexec("Evalu[oó]:\\s*([^(]+)\\s*\\(DNI\\s*([0-9]{6,10})\\)", det_txt))[[1]]
      nom_eval <- if (length(m_eval) >= 2) trimws(m_eval[2]) else ""
      dni_eval <- if (length(m_eval) >= 3) trimws(m_eval[3]) else ""
      
      lider_limpio <- trimws(gsub("^L[IÍ]DER:\\s*", "", as.character(r$Nombres[1]), ignore.case = TRUE))
      
      cuerpo_ui <- tagList(
        tags$div(
          class = "ek-test-meta-card",
          kv_row("Incidencia", "Evaluador distinto al asignado en programación"),
          kv_row("Líder de Módulo", tags$strong(lider_limpio)),
          kv_row("Programado", tags$span(style = if (grepl("No registrado", fmt_persona_ek(dni_prog))) "color: #B45309; font-weight: 600;" else "", fmt_persona_ek(dni_prog))),
          kv_row("Quien evaluó", tags$strong(fmt_persona_ek(dni_eval, nom_eval))),
          kv_row("Alcance afectado", alcance_txt),
          kv_row("Fecha de evaluación", sprintf("%s (%s)", fec_lbl, as.character(r$Semana[1])))
        )
      )
    } else if (es_fuera_fecha) {
      dni_ev <- trimws(as.character(r$DNI[1]))
      nom_ev <- trimws(as.character(r$Nombres[1]))
      eval_txt <- fmt_persona_ek(dni_ev, nom_ev)
      po_ff <- parsear_valores_resumen(val_orig_txt)
      po_map <- setNames(po_ff$Valor, po_ff$Campo)
      subida_txt <- if ("Subida" %in% names(po_map)) unname(po_map["Subida"]) else "—"
      limite_txt <- if ("Límite" %in% names(po_map)) unname(po_map["Límite"]) else if ("Limite" %in% names(po_map)) unname(po_map["Limite"]) else "—"
      m_ret <- regmatches(det_txt, regexec("\\(\\+[^)]+\\)", det_txt))[[1]]
      ret_txt <- if (length(m_ret) >= 1) gsub("[()]", "", m_ret[1]) else ""
      m_eq  <- regmatches(det_txt, regexec("\\((Con equipo|Sin equipo)\\)", det_txt, ignore.case = TRUE))[[1]]
      eq_txt <- if (length(m_eq) >= 2) m_eq[2] else ""
      
      cuerpo_ui <- tagList(
        tags$div(
          class = "ek-test-meta-card",
          kv_row("Incidencia", if (nzchar(ret_txt)) paste0("Envío posterior a la hora de cierre (", ret_txt, ")") else det_txt),
          kv_row("Evaluador", tags$strong(eval_txt)),
          kv_row("Hora de subida", tags$span(style = "color: #B45309; font-weight: 600; font-variant-numeric: tabular-nums;", subida_txt)),
          kv_row("Hora límite", tags$span(style = "font-variant-numeric: tabular-nums;", paste0(limite_txt, if (nzchar(eq_txt)) paste0(" (", eq_txt, ")") else ""))),
          kv_row("Alcance afectado", alcance_txt),
          kv_row("Fecha de evaluación", sprintf("%s (%s)", fec_lbl, as.character(r$Semana[1])))
        )
      )
    } else {
      dni_ev <- trimws(as.character(r$DNI[1]))
      nom_ev <- trimws(as.character(r$Nombres[1]))
      eval_txt <- if (grepl("^LIDER:", dni_ev, ignore.case = TRUE)) nom_ev else fmt_persona_ek(dni_ev, nom_ev)
      
      resumen_kv <- tags$div(
        class = "ek-test-meta-card",
        kv_row("Categoría", cat_txt),
        kv_row("Evaluador", tags$strong(eval_txt)),
        kv_row("Alcance", alcance_txt),
        kv_row("Fecha", sprintf("%s (%s)", fec_lbl, as.character(r$Semana[1]))),
        kv_row("Detalle", tags$span(style = "font-weight: 400; color: #3F3F46; max-width: 440px;", det_txt))
      )
      
      # Construir tabla horizontal por punto (todos los puntos del grupo con los campos en columnas)
      r_ord <- r %>%
        mutate(.pto_ord = coalesce(suppressWarnings(as.integer(Punto)), 999L)) %>%
        arrange(.pto_ord)
      
      parsed_rows <- lapply(seq_len(nrow(r_ord)), function(i) {
        vo_i <- as.character(r_ord$Valores_Originales[i])
        vc_i <- as.character(r_ord$Valores_Corregidos[i])
        ob_i <- trimws(as.character(r_ord$Observacion_Datos[i]))
        es_i <- trimws(as.character(r_ord$Estado_Error[i]))
        is_del_i <- grepl("elimin", ob_i, ignore.case = TRUE) || grepl("elimin", vc_i, ignore.case = TRUE)
        is_cor_i <- !is_del_i && grepl("correg", es_i, ignore.case = TRUE) && !is.na(vc_i) && nzchar(trimws(vc_i)) && trimws(vc_i) != "-"
        po <- parsear_valores_resumen(vo_i)
        pc <- if (is_cor_i) parsear_valores_resumen(vc_i) else tibble(Campo = character(0), Valor = character(0))
        list(
          pto    = r_ord$Punto[i],
          is_del = is_del_i,
          is_cor = is_cor_i,
          orig   = setNames(po$Valor, po$Campo),
          corr   = setNames(pc$Valor, pc$Campo)
        )
      })
      
      # Orden horizontal de columnas según labor
      cols_pref_h <- if (is_flores_r) {
        c("Botones Florales", "Flores", "Yemas Hinchadas", "Muestra", "Total Órganos")
      } else {
        c("Bayas Pequeñas", "Bayas Gr. Verdes", "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras", "Bayas Cosechables", "Total Plantas", "Muestra", "Total Órganos")
      }
      cols_presentes <- unique(unlist(lapply(parsed_rows, function(x) c(names(x$orig), names(x$corr)))))
      cols_h <- c(intersect(cols_pref_h, cols_presentes), setdiff(cols_presentes, cols_pref_h))
      
      # Etiquetas cortas para encabezados horizontales limpios
      lbl_corto_h <- c(
        "Botones Florales"  = "Botones",
        "Flores"            = "Flores",
        "Yemas Hinchadas"   = "Yemas",
        "Bayas Pequeñas"    = "B. Peq",
        "Bayas Gr. Verdes"  = "B. Gr",
        "Fase 1"            = "F1",
        "Fase 2"            = "F2",
        "Bayas Cremas"      = "Cremas",
        "Bayas Maduras"     = "Maduras",
        "Bayas Cosechables" = "Cosech",
        "Total Plantas"     = "Plantas",
        "Muestra"           = "Muestra",
        "Total Órganos"     = "Total"
      )
      
      diff_ui <- if (length(cols_h) > 0) {
        n_cor_pts <- sum(vapply(parsed_rows, function(x) x$is_cor, logical(1)))
        n_del_pts <- sum(vapply(parsed_rows, function(x) x$is_del, logical(1)))
        badge_tbl_cls <- if (n_del_pts > 0) "is-del" else if (n_cor_pts > 0) "is-ok" else "is-muted"
        badge_tbl_txt <- if (n_del_pts > 0) {
          sprintf("%d eliminado%s", n_del_pts, if (n_del_pts == 1L) "" else "s")
        } else if (n_cor_pts > 0) {
          sprintf("%d de %d corregido%s", n_cor_pts, length(parsed_rows), if (n_cor_pts == 1L) "" else "s")
        } else {
          sprintf("%d punto%s sin edición", length(parsed_rows), if (length(parsed_rows) == 1L) "" else "s")
        }
        
        vars_err_h <- cols_h[vapply(cols_h, function(cn) {
          pat_cn <- if (cn == "Bayas Gr. Verdes") "Bayas Grandes Verdes|Bayas Gr" else if (cn == "Total Órganos") "TOTAL [ÓO]RGANOS" else cn
          grepl(pat_cn, det_txt, ignore.case = TRUE)
        }, logical(1))]
        
        th_cols <- lapply(cols_h, function(cn) {
          lbl <- if (cn %in% names(lbl_corto_h)) unname(lbl_corto_h[cn]) else cn
          if (cn %in% vars_err_h) {
            tags$th(class = "ek-err-col-head", tags$span(class = "ek-err-col-dot"), lbl)
          } else {
            tags$th(lbl)
          }
        })
        
        tr_pts <- lapply(parsed_rows, function(pr) {
          pto_tag <- if (is.na(pr$pto)) tags$span(class = "ek-test-pill-readonly", "Todos") else tags$span(class = paste0("dig-pto-chip pto-", pr$pto), paste0("P", pr$pto))
          est_tag <- if (pr$is_del) {
            tags$span(class = "ek-diff-status-pill is-del", "Eliminado")
          } else if (pr$is_cor) {
            tags$span(class = "ek-diff-status-pill is-ok", "Corregido")
          } else {
            tags$span(class = "ek-diff-status-pill is-muted", "Detectado")
          }
          
          tds <- lapply(cols_h, function(cn) {
            va <- if (cn %in% names(pr$orig)) unname(pr$orig[cn]) else "—"
            vc <- if (cn %in% names(pr$corr)) unname(pr$corr[cn]) else NULL
            es_c_err <- cn %in% vars_err_h
            if (pr$is_del) {
              tags$td(class = "ek-diff-val-old", va)
            } else if (pr$is_cor && !is.null(vc)) {
              na_v <- suppressWarnings(as.numeric(gsub(",", "", va)))
              nc_v <- suppressWarnings(as.numeric(gsub(",", "", vc)))
              cam  <- ifelse(!is.na(na_v) & !is.na(nc_v), abs(nc_v - na_v) > 1e-6, va != vc)
              if (isTRUE(cam)) {
                tags$td(
                  style = "text-align: right; white-space: nowrap;",
                  tags$span(class = "ek-diff-val-old", style = "margin-right: 4px; font-size: 11.5px;", va),
                  tags$span(style = "color: #A1A1AA; margin-right: 4px;", "→"),
                  tags$span(class = "ek-diff-val-new", vc)
                )
              } else {
                tags$td(class = "ek-diff-val-same", vc)
              }
            } else {
              td_cls <- if (es_c_err) "ek-err-cell-focus" else if (cn == "Total Órganos") "ek-diff-field" else "ek-diff-val-same"
              tags$td(class = td_cls, style = "text-align: right;", va)
            }
          })
          
          tags$tr(
            class = if (pr$is_cor) "is-changed" else NULL,
            tags$td(pto_tag),
            tds,
            tags$td(style = "text-align: right;", est_tag)
          )
        })
        
        tags$div(
          class = "ek-diff-card",
          tags$div(
            class = "ek-diff-card-head",
            tags$span(class = "ek-diff-card-title", "Puntos comparados de la válvula"),
            tags$span(class = paste("ek-diff-status-pill", badge_tbl_cls), badge_tbl_txt)
          ),
          tags$div(
            style = "overflow-x: auto;",
            tags$table(
              class = "ek-diff-table",
              tags$thead(tags$tr(tags$th("Pto"), th_cols, tags$th("Estado"))),
              tags$tbody(tr_pts)
            )
          )
        )
      } else {
        NULL
      }
      
      cuerpo_ui <- tagList(resumen_kv, diff_ui)
    }
    
    mostrar_obs <- !is.na(obs_txt) && nzchar(obs_txt) && tolower(obs_txt) != tolower(cat_txt)
    puede_editar_directo <- !es_mala_prog && !es_fuera_fecha && !es_corregido && !es_eliminado && identical(rv$vista_activa, "auditoria_detallada")
    rv_dig_modal$resumen_target <- if (puede_editar_directo) r else NULL
    
    showModal(modalDialog(
      title = tags$div(
        class = "ek-test-modal-head",
        tags$div(
          style = "display: flex; align-items: center; justify-content: space-between; gap: 10px; width: 100%;",
          tags$div(
            class = "dig-modal-title-row",
            tags$span(class = "ek-test-modal-title", sprintf("M%s-T%s-V%s", r$Modulo[1], r$Turno[1], r$Valvula[1])),
            if (!is.na(r$VARIEDAD[1]) && nzchar(r$VARIEDAD[1])) tags$span(class = "dig-modal-var-pill", r$VARIEDAD[1]),
            tags$span(class = paste0("dig-modal-labor-pill ", if (is_flores_r) "is-flores" else "is-fases"), lab_pill_txt)
          ),
          tags$span(class = paste("ek-diff-status-pill", estado_pill_cls), estado_pill_txt)
        )
      ),
      size = if (!es_mala_prog && !es_fuera_fecha && (!is_flores_r || nrow(r) > 1L)) "l" else "m",
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cerrar"),
        if (puede_editar_directo) {
          actionButton("btn_ir_editar_desde_resumen", label = "Editar válvula →", class = "btn btn-success")
        }
      ),
      tags$div(
        class = "ek-test-modal-body",
        cuerpo_ui,
        tags$div(
          class = "ek-diff-meta-foot",
          if (mostrar_obs) {
            tags$div(
              tags$span(class = "ek-diff-meta-lbl", "Observación: "),
              tags$span(class = "ek-diff-meta-val", obs_txt)
            )
          } else {
            tags$div(tags$span(class = "ek-diff-meta-lbl", cat_txt))
          },
          tags$div(
            class = "ek-diff-meta-ts",
            sprintf("Registrado: %s", as.character(r$Fecha_Hora_Registro[1]))
          )
        )
      )
    ))
  }
  
  observeEvent(input$btn_ir_editar_desde_resumen, {
    r <- rv_dig_modal$resumen_target
    req(!is.null(r), nrow(r) >= 1)
    cat_t   <- as.character(r$Categoria_Error[1])
    mod_v   <- as.character(r$Modulo[1])
    tur_v   <- as.character(r$Turno[1])
    vlv_v   <- as.character(r$Valvula[1])
    var_v   <- as.character(r$VARIEDAD[1])
    fec_v   <- extraer_solo_fecha(r$Fecha[1])[1]
    sem_v   <- suppressWarnings(as.integer(r$Semana_Num[1]))
    is_fl   <- grepl("flores", as.character(r$Labor[1]), ignore.case = TRUE)
    lab_k   <- if (is_fl) "flores" else "fases"
    es_mala <- grepl("mala evaluaci", cat_t, ignore.case = TRUE)
    
    filas_ed <- obtener_filas_bd_valvula(
      df_bd            = datos_bd_completa(),
      modulo_sel       = mod_v,
      turno_sel        = tur_v,
      valvula_sel      = vlv_v,
      variedad_sel     = var_v,
      labor_tipo       = lab_k,
      sem_num          = sem_v,
      fecha_d          = fec_v,
      solo_fila_exacta = FALSE
    )
    if (is.null(filas_ed) || nrow(filas_ed) == 0) {
      session$sendCustomMessage("showSonnerToast", list(
        type = "info",
        title = "Sin filas editables en la vista activa",
        description = "Verifica que la semana activa coincida con el registro seleccionado."
      ))
      return()
    }
    
    rv_dig_modal$labor              <- lab_k
    rv_dig_modal$modo               <- if (es_mala) "mala_eval" else "digitacion"
    rv_dig_modal$filas_edicion      <- filas_ed
    rv_dig_modal$categoria_edicion  <- if (es_mala) "Mala Evaluación" else "Error de Digitación"
    rv_dig_modal$detalle_error_orig <- as.character(r$Detalle_Error_Original[1])
    
    showModal(modalDialog(
      title = tags$div(
        class = "ek-test-modal-head",
        tags$div(
          class = "dig-modal-title-row",
          tags$span(class = "ek-test-modal-title", sprintf("Corregir M%s-T%s-V%s", mod_v, tur_v, vlv_v)),
          if (nzchar(var_v)) tags$span(class = "dig-modal-var-pill", var_v),
          tags$span(class = paste0("dig-modal-labor-pill ", if (is_fl) "is-flores" else "is-fases"), as.character(r$Labor[1]))
        ),
        tags$div(class = "ek-test-modal-sub", sprintf("%d punto(s) · %s · %s", nrow(filas_ed), if (!is.na(fec_v)) format(fec_v, "%d/%m/%Y") else "", cat_t))
      ),
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Cerrar"),
      tags$div(
        class = "dig-modal-body",
        construir_panel_edicion_modal(
          filas_bd                  = filas_ed,
          is_flores                 = is_fl,
          categoria_err             = if (es_mala) "Mala Evaluación" else "Error de Digitación",
          obs_choices               = if (es_mala) {
            c("Actualizado por mala evaluación", "Mala evaluación", "Actualizado por error de digitación", "Error de digitación")
          } else {
            c("Actualizado por error de digitación", "Error de digitación", "Actualizado por mala evaluación")
          },
          obs_default               = if (es_mala) "Actualizado por mala evaluación" else "Actualizado por error de digitación",
          permitir_editar_ubicacion = FALSE,
          permitir_eliminar         = FALSE
        )
      )
    ))
  })
  
  observeEvent(input$tabla_audit_resumen_errores_rows_selected, {
    sel_idx <- input$tabla_audit_resumen_errores_rows_selected
    req(length(sel_idx) > 0)
    grps <- datos_resumen_errores_f2_agrup()$grupos
    req(length(grps) >= sel_idx[1])
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_audit_resumen_errores"), NULL), error = function(e) NULL)
    mostrar_modal_detalle_error_ek(grps[[sel_idx[1]]])
  })
  
  observeEvent(input$tabla_val_resumen_f1_rows_selected, {
    sel_idx <- input$tabla_val_resumen_f1_rows_selected
    req(length(sel_idx) > 0)
    grps <- datos_resumen_errores_f1_agrup()$grupos
    req(length(grps) >= sel_idx[1])
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_val_resumen_f1"), NULL), error = function(e) NULL)
    mostrar_modal_detalle_error_ek(grps[[sel_idx[1]]])
  })
  
  # Modal de transparencia: Umbrales Empíricos Campaña 2026 (P50 / P85 / P90 / P95)
  observeEvent(input$btn_ver_umbrales_2026, {
    is_flores <- identical(rv_audit$labor, "flores")
    es_mala   <- identical(rv_audit$subtab, "mala_eval")
    lab_lbl   <- if (is_flores) "Conteo de Flores" else "Conteo de Fases"
    df_h      <- hist_ref_auditoria()
    
    if (!es_mala) {
      bl <- tryCatch(calcular_baseline_dispersion_2026(df_h, es_flores = is_flores), error = function(e) NULL)
      if (is.null(bl) || nrow(bl$ref_est) == 0) {
        session$sendCustomMessage("showSonnerToast", list(type = "info", title = "Sin datos suficientes", description = "Aún no hay histórico suficiente en Campaña 2026 para estimar umbrales."))
        return()
      }
      tbl_est <- bl$ref_est %>%
        arrange(.estadio)
      
      rows_est <- lapply(seq_len(nrow(tbl_est)), function(i) {
        tags$tr(
          tags$td(class = "ek-diff-field", tbl_est$.estadio[i]),
          tags$td(class = "ek-diff-val-same", format(tbl_est$.n_ref_g[i], big.mark = ",")),
          tags$td(class = "ek-diff-val-same", sprintf("%.0f%% / %.1f", tbl_est$.cv_p50_g[i], tbl_est$.sd_p50_g[i])),
          tags$td(class = "ek-diff-val-same", sprintf("%.0f%% / %.1f", tbl_est$.cv_p85_g[i], tbl_est$.sd_p85_g[i])),
          tags$td(class = "ek-diff-delta is-neg", sprintf("%.0f%% / %.1f", tbl_est$.cv_p90_g[i], tbl_est$.sd_p90_g[i])),
          tags$td(class = "ek-diff-val-old", style = "text-decoration:none; font-weight:700;", sprintf("%.0f%% / %.1f", tbl_est$.cv_p95_g[i], tbl_est$.sd_p95_g[i]))
        )
      })
      
      showModal(modalDialog(
        title = tags$div(
          class = "ek-test-modal-head",
          tags$div(
            class = "dig-modal-title-row",
            tags$span(class = "ek-test-modal-title", "Umbrales Empíricos de Dispersión · Campaña 2026"),
            tags$span(class = paste0("dig-modal-labor-pill ", if (is_flores) "is-flores" else "is-fases"), lab_lbl)
          ),
          tags$div(class = "ek-test-modal-sub", sprintf("Calibrado automáticamente sobre %s evaluaciones de válvulas (CV %% / SD en órganos por planta).", format(bl$n_total, big.mark = ",")))
        ),
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Cerrar"),
        tags$div(
          class = "ek-test-modal-body",
          tags$div(
            class = "ek-diff-card",
            tags$div(
              class = "ek-diff-card-head",
              tags$span(class = "ek-diff-card-title", "Límites por Estadio (CV % / Desviación Estándar)"),
              tags$span(class = "ek-diff-status-pill is-muted", "Doble candado: CV + SD")
            ),
            tags$table(
              class = "ek-diff-table",
              tags$thead(tags$tr(
                tags$th("Estadio"), tags$th("N válvulas"), tags$th("Mediana (P50)"),
                tags$th("Obs. (P85)"), tags$th("Media (P90)"), tags$th("Alta (P95)")
              )),
              tags$tbody(rows_est)
            )
          ),
          tags$div(
            class = "ek-test-callout is-info",
            tags$span(class = "ek-test-callout-text", "Un punto se marca solo cuando supera simultáneamente el percentil de CV (%) y el de SD para su estadio y tamaño de muestra, filtrando conteos cercanos a cero.")
          )
        )
      ))
    } else {
      # Construir hist_weekly para mostrar baseline de Mala Evaluación
      pat_lab <- if (is_flores) "flores" else "fases"
      col_lab_h <- names(df_h)[grepl("^tipo.*eval|^evalua", names(df_h), ignore.case = TRUE) & !grepl("fecha", names(df_h), ignore.case = TRUE)][1]
      sub_h <- if (!is.na(col_lab_h)) df_h[grepl(pat_lab, df_h[[col_lab_h]], ignore.case = TRUE), , drop = FALSE] else df_h
      cl_h  <- extraer_claves_semana_valvula(sub_h)
      tot_h <- calcular_total_organos_bd(sub_h, tipo_eval = if (is_flores) "Flores" else "Fases")
      mue_h <- extraer_muestra_bd(sub_h, tipo_eval = if (is_flores) "Flores" else "Fases")
      col_vh <- names(sub_h)[grepl("^varie", names(sub_h), ignore.case = TRUE)][1]
      vh <- if (!is.na(col_vh)) toupper(trimws(as.character(sub_h[[col_vh]]))) else rep("", nrow(sub_h))
      hw <- tibble(.anio_k = cl_h$anio_k, .sem_k = cl_h$sem_k, .mod_k = cl_h$mod_k, .tur_k = cl_h$tur_k, .val_k = cl_h$val_k, .var_k = coalesce(vh, ""), .tot = tot_h, .mues = mue_h) %>%
        filter(!is.na(.sem_k), nzchar(.mod_k), !is.na(.tur_k), !is.na(.val_k)) %>%
        group_by(.anio_k, .sem_k, .mod_k, .tur_k, .val_k) %>%
        summarise(.var_k = first(.var_k[nzchar(.var_k)]), .prom_sem = { sm <- sum(.mues[!is.na(.mues) & .mues > 0]); if (sm > 0) round(sum(.tot, na.rm = TRUE) / sm, 1) else round(mean(.tot, na.rm = TRUE), 1) }, .groups = "drop")
      bl_m <- tryCatch(calcular_baseline_mala_eval_2026(hw, es_flores = is_flores), error = function(e) NULL)
      if (is.null(bl_m) || nrow(bl_m$ref_dir) == 0) {
        session$sendCustomMessage("showSonnerToast", list(type = "info", title = "Sin datos suficientes", description = "No hay suficientes transiciones semanales para mostrar umbrales."))
        return()
      }
      tbl_m <- if (nrow(bl_m$ref_var_dir) > 0) {
        bl_m$ref_var_dir %>% arrange(.var_k, .dir_peer) %>% mutate(Grupo = paste0(.var_k, " · ", ifelse(.dir_peer == "Caida", "Caída", "Subida")))
      } else {
        bl_m$ref_dir %>% transmute(Grupo = ifelse(.dir_peer == "Caida", "Global · Caída", "Global · Subida"), .n_ref = .n_ref_g, .exc_p85 = .exc_p85_g, .exc_p90 = .exc_p90_g, .exc_p95 = .exc_p95_g, .dif_p85 = .dif_p85_g, .dif_p90 = .dif_p90_g, .dif_p95 = .dif_p95_g)
      }
      rows_m <- lapply(seq_len(nrow(tbl_m)), function(i) {
        tags$tr(
          tags$td(class = "ek-diff-field", tbl_m$Grupo[i]),
          tags$td(class = "ek-diff-val-same", format(tbl_m$.n_ref[i], big.mark = ",")),
          tags$td(class = "ek-diff-val-same", sprintf("%.0f%% / %.1f", tbl_m$.exc_p85[i], tbl_m$.dif_p85[i])),
          tags$td(class = "ek-diff-delta is-neg", sprintf("%.0f%% / %.1f", tbl_m$.exc_p90[i], tbl_m$.dif_p90[i])),
          tags$td(class = "ek-diff-val-old", style = "text-decoration:none; font-weight:700;", sprintf("%.0f%% / %.1f", tbl_m$.exc_p95[i], tbl_m$.dif_p95[i]))
        )
      })
      showModal(modalDialog(
        title = tags$div(
          class = "ek-test-modal-head",
          tags$div(
            class = "dig-modal-title-row",
            tags$span(class = "ek-test-modal-title", "Umbrales Empíricos Inter-Semanales · Campaña 2026"),
            tags$span(class = paste0("dig-modal-labor-pill ", if (is_flores) "is-flores" else "is-fases"), lab_lbl)
          ),
          tags$div(class = "ek-test-modal-sub", sprintf("Calibrado sobre %s transiciones semanales (Exceso %% vs pares de la misma variedad / Δ absoluto en órg./pl.).", format(bl_m$n_total, big.mark = ",")))
        ),
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Cerrar"),
        tags$div(
          class = "ek-test-modal-body",
          tags$div(
            class = "ek-diff-card",
            tags$div(
              class = "ek-diff-card-head",
              tags$span(class = "ek-diff-card-title", "Límites por Variedad y Dirección (Exceso vs Pares % / Δ Órg./Pl.)"),
              tags$span(class = "ek-diff-status-pill is-muted", "Peer Benchmark 2026")
            ),
            tags$div(
              style = "max-height: 46vh; overflow-y: auto;",
              tags$table(
                class = "ek-diff-table",
                tags$thead(tags$tr(
                  tags$th("Variedad · Dirección"), tags$th("N trans."),
                  tags$th("Sensible (P85)"), tags$th("Media (P90)"), tags$th("Alta (P95)")
                )),
                tags$tbody(rows_m)
              )
            )
          )
        )
      ))
    }
  })
  
  # 3. Pestaña: Error de Duplicidad (Puntos evaluados más de una vez)
  output$tabla_audit_duplicidad <- renderDT({
    is_flores <- (rv_audit$labor == "flores")
    df <- if (is_flores) datos_flores_duplicados_display() else datos_fases_duplicados_display()
    req(df)
    
    dt <- datatable(
      df,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en duplicados:",
          searchPlaceholder = "Filtrar por válvula o punto...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros duplicados (clic para editar o eliminar)",
          infoEmpty = "Sin registros duplicados",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
    
    if ("Repeticiones" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Repeticiones",
        backgroundColor = "#FAF5FF",
        color = "#7E22CE",
        fontWeight = "700"
      )
    }
    
    if ("Tipo de Inconsistencia" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Tipo de Inconsistencia",
        color = "#6B21A8",
        fontWeight = "600"
      )
    }
    
    if ("Nombres" %in% names(df)) {
      dt <- dt %>% formatStyle("Nombres", fontWeight = "600", color = "#0F172A")
    }
    
    dt
  }, server = FALSE)
  
  # 4. Pestaña: No Programados & Muestras Incompletas
  output$tabla_audit_noprog <- renderDT({
    is_flores <- (rv_audit$labor == "flores")
    df <- if (is_flores) datos_flores_noprog_display() else datos_fases_noprog_display()
    req(df)
    
    dt <- datatable(
      df,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover tabla-clickable-dig",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en no programados:",
          searchPlaceholder = "Filtrar por incidencia, evaluador o válvula...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros (clic para editar o eliminar)",
          infoEmpty = "Sin registros fuera de programación",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
    
    if ("Severidad" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Severidad",
        backgroundColor = styleEqual(c("Crítica", "Alta", "Media", "Baja"), c("#FCE7F3", "#FEE2E2", "#FEF3C7", "#F1F5F9")),
        color = styleEqual(c("Crítica", "Alta", "Media", "Baja"), c("#9D174D", "#991B1B", "#92400E", "#475569")),
        fontWeight = "700"
      )
    }
    
    if ("Tipo de Incidencia" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Tipo de Incidencia",
        color = "#C2410C",
        fontWeight = "600"
      )
    }
    
    if ("Nombres" %in% names(df)) {
      dt <- dt %>% formatStyle("Nombres", fontWeight = "600", color = "#0F172A")
    }
    
    if ("Programado a" %in% names(df)) {
      dt <- dt %>% formatStyle("Programado a", fontWeight = "600", color = "#1E293B")
    }
    
    dt
  }, server = FALSE)
  
  # Modal directo de edición para Duplicidad, No Programados y Datos
  abrir_modal_edicion_directa_error <- function(filas_ed,
                                                is_flores,
                                                categoria_err,
                                                detalle_err,
                                                mod_val,
                                                tur_val,
                                                vlv_val,
                                                var_val,
                                                fec_lbl,
                                                nom_val,
                                                obs_choices,
                                                obs_default,
                                                permitir_ubicacion = TRUE,
                                                permitir_eliminar  = TRUE,
                                                filas_contexto     = NULL) {
    if (is.null(filas_ed) || nrow(filas_ed) == 0) {
      session$sendCustomMessage("showSonnerToast", list(
        type        = "warning",
        title       = "Registro no editable",
        description = "Esta fila corresponde a una alerta de muestra faltante o no tiene fila física en Datos."
      ))
      return(invisible(NULL))
    }
    
    rv_dig_modal$filas_edicion      <- filas_ed
    rv_dig_modal$categoria_edicion  <- categoria_err
    rv_dig_modal$detalle_error_orig <- detalle_err
    rv_dig_modal$labor              <- if (is_flores) "flores" else "fases"
    
    labor_lbl <- if (is_flores) "Conteo de Flores" else "Conteo de Fases"
    
    # Tabla de solo lectura con los otros puntos (no duplicados) del mismo grupo/válvula
    tabla_contexto_ui <- if (!is.null(filas_contexto) && is.data.frame(filas_contexto) && nrow(filas_contexto) > 0) {
      cols_ctx_pref <- if (is_flores) {
        c("Punto", "Fecha", "Evaluación Fecha", "Fecha Subida", "DNI", "Nombres", "VARIEDAD",
          "Botones Florales", "Flores", "Muestra", "TOTAL ORGANOS")
      } else {
        c("Punto", "Fecha", "Evaluación Fecha", "Fecha Subida", "DNI", "Nombres", "VARIEDAD",
          "Bayas Pequeñas", "Bayas Grandes Verdes", "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras",
          "Muestra", "TOTAL ORGANOS")
      }
      cols_ctx <- intersect(cols_ctx_pref, names(filas_contexto))
      df_ctx <- filas_contexto[, cols_ctx, drop = FALSE]
      if ("Punto" %in% names(df_ctx)) {
        df_ctx <- df_ctx[order(suppressWarnings(as.numeric(df_ctx$Punto)), seq_len(nrow(df_ctx))), , drop = FALSE]
      }
      fmt_ctx_val <- function(v, nm) {
        if (is.na(v)) return("—")
        if (inherits(v, "POSIXt")) {
          return(if (identical(nm, "Fecha")) format(v, "%d/%m/%Y") else format(v, "%d/%m %H:%M:%S"))
        }
        if (inherits(v, "Date")) return(format(v, "%d/%m/%Y"))
        s <- trimws(as.character(v))
        if (!nzchar(s)) "—" else s
      }
      ren_lbl <- c(
        "Evaluación Fecha" = "Hora Registro",
        "Fecha Subida"     = "Hora Subida",
        "Nombres"          = "Evaluador",
        "VARIEDAD"         = "Variedad",
        "Botones Florales" = "Botones",
        "Bayas Pequeñas"   = "B. Peq.",
        "Bayas Grandes Verdes" = "B. Gr.",
        "Bayas Cremas"     = "Cremas",
        "Bayas Maduras"    = "Maduras",
        "TOTAL ORGANOS"    = "Total Órg."
      )
      hdrs_ctx <- vapply(names(df_ctx), function(nm) if (nm %in% names(ren_lbl)) ren_lbl[[nm]] else nm, character(1))
      
      tags$div(
        style = "margin-bottom: 14px; border: 1px solid #e4e4e7; border-radius: 10px; background: #fafafa; padding: 12px 14px;",
        tags$div(
          style = "display: flex; align-items: center; justify-content: space-between; margin-bottom: 8px;",
          tags$div(
            style = "display: flex; align-items: center; gap: 7px;",
            tags$span(style = "width: 6px; height: 6px; border-radius: 999px; background: #0284c7; display: inline-block;"),
            tags$span(style = "font-size: 12px; font-weight: 600; color: #09090b;", "Otros puntos de esta válvula (solo lectura · referencia)"),
            tags$span(style = "font-size: 11px; color: #71717a;", "Compara evaluador, horario de envío y conteos")
          ),
          tags$span(
            style = "font-size: 11px; font-weight: 600; color: #52525b; background: #ffffff; border: 1px solid #e4e4e7; border-radius: 999px; padding: 1px 8px; font-variant-numeric: tabular-nums;",
            sprintf("%d punto%s", nrow(df_ctx), if (nrow(df_ctx) == 1L) "" else "s")
          )
        ),
        tags$div(
          style = "overflow-x: auto; border: 1px solid #e4e4e7; border-radius: 8px; background: #ffffff;",
          tags$table(
            style = "width: 100%; border-collapse: collapse; font-size: 11.5px; font-variant-numeric: tabular-nums;",
            tags$thead(
              tags$tr(
                lapply(hdrs_ctx, function(h) {
                  tags$th(
                    style = "padding: 6px 8px; text-align: left; font-size: 10.5px; font-weight: 600; color: #71717a; background: #fafafa; border-bottom: 1px solid #e4e4e7; white-space: nowrap;",
                    h
                  )
                })
              )
            ),
            tags$tbody(
              lapply(seq_len(nrow(df_ctx)), function(i) {
                tags$tr(
                  style = "border-bottom: 1px solid #f4f4f5;",
                  lapply(seq_len(ncol(df_ctx)), function(j) {
                    nm_c <- names(df_ctx)[j]
                    val_s <- fmt_ctx_val(df_ctx[[j]][i], nm_c)
                    fw_c <- if (nm_c %in% c("Punto", "Nombres", "TOTAL ORGANOS")) "600" else "400"
                    tags$td(
                      style = sprintf("padding: 6px 8px; color: #18181b; font-weight: %s; white-space: nowrap;", fw_c),
                      val_s
                    )
                  })
                )
              })
            )
          )
        )
      )
    } else NULL
    
    showModal(modalDialog(
      title = tags$div(
        class = "dig-modal-header",
        tags$div(
          class = "dig-modal-header-left",
          tags$div(
            tags$div(
              class = "dig-modal-title-row",
              tags$span(class = "dig-modal-title", sprintf("%s · M%s-T%s-V%s", categoria_err, mod_val, tur_val, vlv_val)),
              if (nzchar(var_val)) tags$span(class = "dig-modal-var-pill", var_val),
              tags$span(class = paste0("dig-modal-labor-pill ", if (is_flores) "is-flores" else "is-fases"), labor_lbl)
            ),
            tags$div(
              class = "dig-modal-subtitle",
              sprintf("Fecha: %s · Evaluador: %s · %d registro(s) seleccionado(s)", fec_lbl, nom_val, nrow(filas_ed))
            )
          )
        )
      ),
      size = "l",
      easyClose = TRUE,
      fade = TRUE,
      footer = tagList(
        modalButton("Cerrar")
      ),
      tags$div(
        class = "dig-modal-body",
        tags$div(
          class = "dig-modal-banner is-media",
          tags$div(
            class = "dig-modal-banner-left",
            tags$span(class = "dig-modal-banner-dot is-media"),
            tags$div(
              tags$div(class = "dig-modal-banner-title", detalle_err),
              tags$div(class = "dig-modal-banner-sub", "Al guardar o eliminar, se actualizará la tabla principal Datos y se conservará el registro original del error.")
            )
          )
        ),
        tabla_contexto_ui,
        construir_panel_edicion_modal(
          filas_bd                  = filas_ed,
          is_flores                 = is_flores,
          categoria_err             = categoria_err,
          obs_choices               = obs_choices,
          obs_default               = obs_default,
          permitir_editar_ubicacion = permitir_ubicacion,
          permitir_eliminar         = permitir_eliminar
        )
      )
    ))
  }
  
  # Clic en fila de Duplicidad (Fase 2)
  observeEvent(input$tabla_audit_duplicidad_rows_selected, {
    sel_idx <- input$tabla_audit_duplicidad_rows_selected
    req(length(sel_idx) > 0)
    idx <- sel_idx[1]
    is_flores <- (rv_audit$labor == "flores")
    df_disp <- if (is_flores) datos_flores_duplicados_display() else datos_fases_duplicados_display()
    req(!is.null(df_disp), nrow(df_disp) >= idx)
    fila <- df_disp[idx, , drop = FALSE]
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_audit_duplicidad"), NULL), error = function(e) NULL)
    
    mod_val <- if ("Modulo" %in% names(fila)) as.character(fila$Modulo[1]) else ""
    tur_val <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
    vlv_val <- if ("Valvula" %in% names(fila)) as.character(fila$Valvula[1]) else ""
    var_val <- if ("VARIEDAD" %in% names(fila)) as.character(fila$VARIEDAD[1]) else ""
    pto_val <- if ("Punto" %in% names(fila)) suppressWarnings(as.integer(fila$Punto[1])) else NA_integer_
    fec_raw <- if ("Fecha" %in% names(fila)) fila$Fecha[1] else NA
    fec_val <- extraer_solo_fecha(fec_raw)[1]
    sem_obs <- if (!is.na(fec_val)) as.integer(lubridate::isoweek(fec_val)) else NA_integer_
    nom_val <- if ("Nombres" %in% names(fila)) as.character(fila$Nombres[1]) else "-"
    err_val <- if ("Dictamen Duplicidad" %in% names(fila)) {
      paste0(as.character(fila$`Dictamen Duplicidad`[1]), if ("Acción Requerida" %in% names(fila)) paste0(" · ", as.character(fila$`Acción Requerida`[1])) else "")
    } else if ("Tipo de Inconsistencia" %in% names(fila)) {
      as.character(fila$`Tipo de Inconsistencia`[1])
    } else "Registro duplicado"
    
    # Cargar TODOS los registros de la válvula en la semana (sin filtrar por variedad)
    # para separar: (a) los duplicados editables y (b) los otros puntos no duplicados como referencia de solo lectura
    filas_valv_todas <- obtener_filas_bd_valvula(
      df_bd            = datos_bd_completa(),
      modulo_sel       = mod_val,
      turno_sel        = tur_val,
      valvula_sel      = vlv_val,
      variedad_sel     = NULL,
      labor_tipo       = rv_audit$labor,
      sem_num          = sem_obs,
      fecha_d          = fec_val,
      punto_sel        = pto_val,
      solo_fila_exacta = FALSE
    )
    filas_ed <- filas_valv_todas
    filas_contexto <- NULL
    if (!is.null(filas_valv_todas) && nrow(filas_valv_todas) > 0) {
      f_ed <- extraer_solo_fecha(filas_valv_todas$Fecha)
      p_ed <- if ("Punto" %in% names(filas_valv_todas)) suppressWarnings(as.integer(filas_valv_todas$Punto)) else rep(NA_integer_, nrow(filas_valv_todas))
      m_grp <- rep(TRUE, nrow(filas_valv_todas))
      if (!is.na(fec_val) && any(!is.na(f_ed) & f_ed == fec_val)) m_grp <- m_grp & (!is.na(f_ed) & f_ed == fec_val)
      if (!is.na(pto_val) && any(!is.na(p_ed) & p_ed == pto_val)) m_grp <- m_grp & (!is.na(p_ed) & p_ed == pto_val)
      if (any(m_grp)) {
        filas_ed <- filas_valv_todas[m_grp, , drop = FALSE]
        if (any(!m_grp)) filas_contexto <- filas_valv_todas[!m_grp, , drop = FALSE]
      }
    }
    
    abrir_modal_edicion_directa_error(
      filas_ed           = filas_ed,
      is_flores          = is_flores,
      categoria_err      = "Duplicidad",
      detalle_err        = err_val,
      mod_val            = mod_val,
      tur_val            = tur_val,
      vlv_val            = vlv_val,
      var_val            = var_val,
      fec_lbl            = if (!is.na(fec_val)) format(fec_val, "%d/%m/%Y") else as.character(fec_raw),
      nom_val            = nom_val,
      obs_choices        = c("Actualizado por duplicidad", "Error de duplicidad", "Actualizado por error de digitación"),
      obs_default        = "Actualizado por duplicidad",
      permitir_ubicacion = TRUE,
      permitir_eliminar  = TRUE,
      filas_contexto     = filas_contexto
    )
  })
  
  # Clic en fila de No Programados (Fase 2)
  observeEvent(input$tabla_audit_noprog_rows_selected, {
    sel_idx <- input$tabla_audit_noprog_rows_selected
    req(length(sel_idx) > 0)
    idx <- sel_idx[1]
    is_flores <- (rv_audit$labor == "flores")
    df_disp <- if (is_flores) datos_flores_noprog_display() else datos_fases_noprog_display()
    req(!is.null(df_disp), nrow(df_disp) >= idx)
    fila <- df_disp[idx, , drop = FALSE]
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_audit_noprog"), NULL), error = function(e) NULL)
    
    mod_val <- if ("Modulo" %in% names(fila)) as.character(fila$Modulo[1]) else ""
    tur_val <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
    vlv_val <- if ("Valvula" %in% names(fila)) as.character(fila$Valvula[1]) else ""
    var_val <- if ("VARIEDAD" %in% names(fila)) as.character(fila$VARIEDAD[1]) else ""
    pto_val <- if ("Punto" %in% names(fila)) suppressWarnings(as.integer(fila$Punto[1])) else NA_integer_
    fec_raw <- if ("Fecha" %in% names(fila)) fila$Fecha[1] else NA
    fec_val <- extraer_solo_fecha(fec_raw)[1]
    sem_obs <- if (!is.na(fec_val)) as.integer(lubridate::isoweek(fec_val)) else NA_integer_
    nom_val <- if ("Nombres" %in% names(fila)) as.character(fila$Nombres[1]) else "-"
    err_val <- if ("Tipo de Incidencia" %in% names(fila)) as.character(fila$`Tipo de Incidencia`[1]) else "Incidencia de programación"
    
    filas_ed <- obtener_filas_bd_valvula(
      df_bd            = datos_bd_completa(),
      modulo_sel       = mod_val,
      turno_sel        = tur_val,
      valvula_sel      = vlv_val,
      variedad_sel     = var_val,
      labor_tipo       = rv_audit$labor,
      sem_num          = sem_obs,
      fecha_d          = fec_val,
      punto_sel        = pto_val,
      solo_fila_exacta = !is.na(pto_val)
    )
    
    abrir_modal_edicion_directa_error(
      filas_ed           = filas_ed,
      is_flores          = is_flores,
      categoria_err      = "No Programado",
      detalle_err        = err_val,
      mod_val            = mod_val,
      tur_val            = tur_val,
      vlv_val            = vlv_val,
      var_val            = var_val,
      fec_lbl            = if (!is.na(fec_val)) format(fec_val, "%d/%m/%Y") else as.character(fec_raw),
      nom_val            = nom_val,
      obs_choices        = c("Actualizado por error de programación", "Fuera de fecha", "Actualizado por error de digitación"),
      obs_default        = "Actualizado por error de programación",
      permitir_ubicacion = TRUE,
      permitir_eliminar  = TRUE
    )
  })
  
  # Helper clic en filas de Validación (Eval. No Asignado / Válvula sin Prog. / Futuro)
  abrir_edicion_fila_noprog_f1 <- function(df_disp, idx, proxy_id) {
    req(!is.null(df_disp), nrow(df_disp) >= idx)
    fila <- df_disp[idx, , drop = FALSE]
    tryCatch(DT::selectRows(DT::dataTableProxy(proxy_id), NULL), error = function(e) NULL)
    
    mod_val   <- if ("Módulo" %in% names(fila)) as.character(fila$`Módulo`[1]) else ""
    tur_val   <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
    vlv_val   <- if ("Válvula" %in% names(fila)) as.character(fila$`Válvula`[1]) else ""
    var_val   <- if ("Variedad" %in% names(fila)) as.character(fila$Variedad[1]) else ""
    pto_val   <- if ("Punto" %in% names(fila)) suppressWarnings(as.integer(fila$Punto[1])) else NA_integer_
    fec_raw   <- if ("Fecha Evaluación" %in% names(fila)) fila$`Fecha Evaluación`[1] else NA
    fec_val   <- extraer_solo_fecha(fec_raw)[1]
    sem_obs   <- if (!is.na(fec_val)) as.integer(lubridate::isoweek(fec_val)) else NA_integer_
    nom_val   <- if ("Evaluador" %in% names(fila)) as.character(fila$Evaluador[1]) else "-"
    err_val   <- if ("Motivo Error" %in% names(fila)) as.character(fila$`Motivo Error`[1]) else if ("Tipo de Incidencia" %in% names(fila)) as.character(fila$`Tipo de Incidencia`[1]) else "Ejecutado sin programación"
    labor_str <- if ("Labor" %in% names(fila)) as.character(fila$Labor[1]) else "Conteo"
    is_flores <- !grepl("Fase", labor_str, ignore.case = TRUE)
    
    filas_ed <- obtener_filas_bd_valvula(
      df_bd            = datos_bd_completa(),
      modulo_sel       = mod_val,
      turno_sel        = tur_val,
      valvula_sel      = vlv_val,
      variedad_sel     = var_val,
      labor_tipo       = if (is_flores) "flores" else "fases",
      sem_num          = sem_obs,
      fecha_d          = fec_val,
      punto_sel        = pto_val,
      solo_fila_exacta = !is.na(pto_val)
    )
    
    abrir_modal_edicion_directa_error(
      filas_ed           = filas_ed,
      is_flores          = is_flores,
      categoria_err      = "No Programado",
      detalle_err        = err_val,
      mod_val            = mod_val,
      tur_val            = tur_val,
      vlv_val            = vlv_val,
      var_val            = var_val,
      fec_lbl            = if (!is.na(fec_val)) format(fec_val, "%d/%m/%Y") else as.character(fec_raw),
      nom_val            = nom_val,
      obs_choices        = c("Actualizado por error de programación", "Fuera de fecha", "Actualizado por error de digitación"),
      obs_default        = "Actualizado por error de programación",
      permitir_ubicacion = TRUE,
      permitir_eliminar  = TRUE
    )
  }
  
  # Clic en fila de Eval. No Asignado (Validación Fase 1)
  observeEvent(input$tabla_eval_no_asignado_rows_selected, {
    sel_idx <- input$tabla_eval_no_asignado_rows_selected
    req(length(sel_idx) > 0)
    abrir_edicion_fila_noprog_f1(datos_eval_no_asignado(), sel_idx[1], "tabla_eval_no_asignado")
  })
  
  # Clic en fila de Válvula sin Prog. / Día Inválido (Validación Fase 1)
  observeEvent(input$tabla_valv_futuro_rows_selected, {
    sel_idx <- input$tabla_valv_futuro_rows_selected
    req(length(sel_idx) > 0)
    abrir_edicion_fila_noprog_f1(datos_valv_sin_prog_futuro(), sel_idx[1], "tabla_valv_futuro")
  })
  
  # Clic en fila de Fuera de Fecha (Fase 1): permite editar fecha/ubicación o eliminar duplicados/errores de digitación
  observeEvent(input$tabla_fuera_fecha_rows_selected, {
    sel_idx <- input$tabla_fuera_fecha_rows_selected
    req(length(sel_idx) > 0)
    idx <- sel_idx[1]
    df_disp <- datos_fuera_fecha()
    req(!is.null(df_disp), nrow(df_disp) >= idx)
    fila <- df_disp[idx, , drop = FALSE]
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_fuera_fecha"), NULL), error = function(e) NULL)
    
    mod_val   <- if ("Módulo" %in% names(fila)) as.character(fila$`Módulo`[1]) else ""
    tur_val   <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
    vlv_val   <- if ("Válvula" %in% names(fila)) as.character(fila$`Válvula`[1]) else ""
    var_val   <- if ("Variedad" %in% names(fila)) as.character(fila$Variedad[1]) else ""
    pto_val   <- if ("Punto" %in% names(fila)) suppressWarnings(as.integer(fila$Punto[1])) else NA_integer_
    fec_raw   <- if ("Fecha Evaluación" %in% names(fila)) fila$`Fecha Evaluación`[1] else NA
    fec_val   <- extraer_solo_fecha(fec_raw)[1]
    sem_obs   <- if (!is.na(fec_val)) as.integer(lubridate::isoweek(fec_val)) else semana_eval_activa()
    nom_val   <- if ("Responsable (Evaluador)" %in% names(fila)) as.character(fila$`Responsable (Evaluador)`[1]) else "-"
    dni_val   <- if ("DNI Responsable" %in% names(fila)) as.character(fila$`DNI Responsable`[1]) else NULL
    err_val   <- if ("Motivo Fuera de Fecha" %in% names(fila)) as.character(fila$`Motivo Fuera de Fecha`[1]) else "Fuera de fecha"
    labor_str <- if ("Labor" %in% names(fila)) as.character(fila$Labor[1]) else "Conteo"
    is_flores <- !grepl("Fase", labor_str, ignore.case = TRUE)
    
    filas_ed <- obtener_filas_bd_valvula(
      df_bd            = datos_bd_completa(),
      modulo_sel       = mod_val,
      turno_sel        = tur_val,
      valvula_sel      = vlv_val,
      variedad_sel     = var_val,
      labor_tipo       = if (is_flores) "flores" else "fases",
      sem_num          = sem_obs,
      fecha_d          = fec_val,
      punto_sel        = pto_val,
      dni_sel          = dni_val,
      solo_fila_exacta = TRUE
    )
    
    es_reeval <- grepl("error de digitación|reevaluado", err_val, ignore.case = TRUE)
    abrir_modal_edicion_directa_error(
      filas_ed           = filas_ed,
      is_flores          = is_flores,
      categoria_err      = if (es_reeval) "Reevaluado en Otro Día" else "Fuera de Fecha",
      detalle_err        = err_val,
      mod_val            = mod_val,
      tur_val            = tur_val,
      vlv_val            = vlv_val,
      var_val            = var_val,
      fec_lbl            = if (!is.na(fec_val)) format(fec_val, "%d/%m/%Y") else as.character(fec_raw),
      nom_val            = nom_val,
      obs_choices        = c("Actualizado por error de digitación", "Fuera de fecha", "Actualizado por error de programación"),
      obs_default        = if (es_reeval) "Actualizado por error de digitación" else "Fuera de fecha",
      permitir_ubicacion = TRUE,
      permitir_eliminar  = TRUE
    )
  })
  
  # Clic en fila de Sobrante (Fase 1): muestra todos los puntos registrados de la válvula para corregir o eliminar el excedente
  observeEvent(input$tabla_sobrante_rows_selected, {
    sel_idx <- input$tabla_sobrante_rows_selected
    req(length(sel_idx) > 0)
    idx <- sel_idx[1]
    df_disp <- datos_val_sobrante()
    req(!is.null(df_disp), nrow(df_disp) >= idx)
    fila <- df_disp[idx, , drop = FALSE]
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_sobrante"), NULL), error = function(e) NULL)
    
    mod_val   <- if ("Módulo" %in% names(fila)) as.character(fila$`Módulo`[1]) else ""
    tur_val   <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
    vlv_val   <- if ("Válvula" %in% names(fila)) as.character(fila$`Válvula`[1]) else ""
    var_val   <- if ("Variedad" %in% names(fila)) as.character(fila$Variedad[1]) else ""
    fec_raw   <- if ("Fecha Programada" %in% names(fila)) fila$`Fecha Programada`[1] else NA
    fec_val   <- extraer_solo_fecha(fec_raw)[1]
    sem_obs   <- semana_eval_activa()
    nom_val   <- if ("Responsable Programado" %in% names(fila)) as.character(fila$`Responsable Programado`[1]) else "-"
    err_val   <- if ("Tipo de Sobrante" %in% names(fila)) as.character(fila$`Tipo de Sobrante`[1]) else "Puntos sobrantes"
    labor_str <- if ("Labor Programada" %in% names(fila)) as.character(fila$`Labor Programada`[1]) else "Conteo"
    is_flores <- !grepl("Fase", labor_str, ignore.case = TRUE)
    
    # En modo "Archivo subido", cargar solo los registros del archivo subido (rv$bd_lote_activo)
    # para no sobrescribir accidentalmente registros previos ya consolidados en RDS (ej. días anteriores).
    df_fuente_sobr <- if (es_alcance_archivo_activo() && !is.null(rv$bd_lote_activo) && nrow(rv$bd_lote_activo) > 0) {
      rv$bd_lote_activo
    } else {
      datos_bd_completa()
    }
    
    filas_ed <- obtener_filas_bd_valvula(
      df_bd            = df_fuente_sobr,
      modulo_sel       = mod_val,
      turno_sel        = tur_val,
      valvula_sel      = vlv_val,
      variedad_sel     = var_val,
      labor_tipo       = if (is_flores) "flores" else "fases",
      sem_num          = sem_obs,
      fecha_d          = NA,
      punto_sel        = NA_integer_,
      solo_fila_exacta = FALSE
    )
    if (nrow(filas_ed) == 0 && !identical(df_fuente_sobr, datos_bd_completa())) {
      filas_ed <- obtener_filas_bd_valvula(
        df_bd            = datos_bd_completa(),
        modulo_sel       = mod_val,
        turno_sel        = tur_val,
        valvula_sel      = vlv_val,
        variedad_sel     = var_val,
        labor_tipo       = if (is_flores) "flores" else "fases",
        sem_num          = sem_obs,
        fecha_d          = NA,
        punto_sel        = NA_integer_,
        solo_fila_exacta = FALSE
      )
    }
    
    abrir_modal_edicion_directa_error(
      filas_ed           = filas_ed,
      is_flores          = is_flores,
      categoria_err      = "Sobrante",
      detalle_err        = err_val,
      mod_val            = mod_val,
      tur_val            = tur_val,
      vlv_val            = vlv_val,
      var_val            = var_val,
      fec_lbl            = if (!is.na(fec_val)) format(fec_val, "%d/%m/%Y") else as.character(fec_raw),
      nom_val            = nom_val,
      obs_choices        = c("Eliminado por punto sobrante", "Actualizado por error de programación", "Actualizado por error de digitación"),
      obs_default        = "Eliminado por punto sobrante",
      permitir_ubicacion = TRUE,
      permitir_eliminar  = TRUE
    )
  })
  
  # Clic en fila de Datos BD (Fase 2)
  observeEvent(input$tabla_audit_datos_rows_selected, {
    sel_idx <- input$tabla_audit_datos_rows_selected
    req(length(sel_idx) > 0)
    idx <- sel_idx[1]
    is_flores <- (rv_audit$labor == "flores")
    df_disp <- if (is_flores) datos_flores_bd() else datos_fases_bd()
    req(!is.null(df_disp), nrow(df_disp) >= idx)
    fila <- df_disp[idx, , drop = FALSE]
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_audit_datos"), NULL), error = function(e) NULL)
    
    mod_val <- if ("Modulo" %in% names(fila)) as.character(fila$Modulo[1]) else ""
    tur_val <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
    vlv_val <- if ("Valvula" %in% names(fila)) as.character(fila$Valvula[1]) else ""
    var_val <- if ("VARIEDAD" %in% names(fila)) as.character(fila$VARIEDAD[1]) else ""
    pto_val <- if ("Punto" %in% names(fila)) suppressWarnings(as.integer(fila$Punto[1])) else NA_integer_
    fec_raw <- if ("Fecha" %in% names(fila)) fila$Fecha[1] else NA
    fec_val <- extraer_solo_fecha(fec_raw)[1]
    sem_obs <- if (!is.na(fec_val)) as.integer(lubridate::isoweek(fec_val)) else NA_integer_
    nom_val <- if ("Nombres" %in% names(fila)) as.character(fila$Nombres[1]) else "-"
    
    filas_ed <- obtener_filas_bd_valvula(
      df_bd            = datos_bd_completa(),
      modulo_sel       = mod_val,
      turno_sel        = tur_val,
      valvula_sel      = vlv_val,
      variedad_sel     = var_val,
      labor_tipo       = rv_audit$labor,
      sem_num          = sem_obs,
      fecha_d          = fec_val,
      punto_sel        = pto_val,
      solo_fila_exacta = TRUE
    )
    
    abrir_modal_edicion_directa_error(
      filas_ed           = filas_ed,
      is_flores          = is_flores,
      categoria_err      = "Error de Digitación",
      detalle_err        = "Edición directa en tabla principal Datos",
      mod_val            = mod_val,
      tur_val            = tur_val,
      vlv_val            = vlv_val,
      var_val            = var_val,
      fec_lbl            = if (!is.na(fec_val)) format(fec_val, "%d/%m/%Y") else as.character(fec_raw),
      nom_val            = nom_val,
      obs_choices        = c("Actualizado por error de digitación", "Error de digitación", "Actualizado por mala evaluación", "Actualizado por duplicidad", "Actualizado por error de programación", "Fuera de fecha"),
      obs_default        = "Actualizado por error de digitación",
      permitir_ubicacion = TRUE,
      permitir_eliminar  = TRUE
    )
  })
  
  # Clic en fila de Datos (Fase 1)
  observeEvent(input$tabla_datos_rows_selected, {
    sel_idx <- input$tabla_datos_rows_selected
    req(length(sel_idx) > 0)
    idx <- sel_idx[1]
    df_disp <- datos_tabla_datos()
    req(!is.null(df_disp), nrow(df_disp) >= idx)
    fila <- df_disp[idx, , drop = FALSE]
    tryCatch(DT::selectRows(DT::dataTableProxy("tabla_datos"), NULL), error = function(e) NULL)
    
    mod_val   <- if ("Modulo" %in% names(fila)) as.character(fila$Modulo[1]) else ""
    tur_val   <- if ("Turno" %in% names(fila)) as.character(fila$Turno[1]) else ""
    vlv_val   <- if ("Valvula" %in% names(fila)) as.character(fila$Valvula[1]) else ""
    var_val   <- if ("Variedad" %in% names(fila)) as.character(fila$Variedad[1]) else ""
    pto_val   <- if ("Punto" %in% names(fila)) suppressWarnings(as.integer(fila$Punto[1])) else NA_integer_
    fec_raw   <- if ("Fecha de Evaluación" %in% names(fila)) fila$`Fecha de Evaluación`[1] else NA
    fec_val   <- extraer_solo_fecha(fec_raw)[1]
    sem_obs   <- if (!is.na(fec_val)) as.integer(lubridate::isoweek(fec_val)) else NA_integer_
    nom_val   <- if ("Nombres" %in% names(fila)) as.character(fila$Nombres[1]) else "-"
    eval_str  <- if ("Evaluación" %in% names(fila)) as.character(fila$`Evaluación`[1]) else "Conteo"
    is_flores <- !grepl("Fase", eval_str, ignore.case = TRUE)
    
    df_fuente_d <- if (es_datos_archivo_activo() && !is.null(rv$bd_lote_activo) && nrow(rv$bd_lote_activo) > 0) {
      rv$bd_lote_activo
    } else {
      datos_bd_completa()
    }
    
    filas_ed <- obtener_filas_bd_valvula(
      df_bd            = df_fuente_d,
      modulo_sel       = mod_val,
      turno_sel        = tur_val,
      valvula_sel      = vlv_val,
      variedad_sel     = var_val,
      labor_tipo       = if (is_flores) "flores" else "fases",
      sem_num          = sem_obs,
      fecha_d          = fec_val,
      punto_sel        = pto_val,
      solo_fila_exacta = TRUE
    )
    
    abrir_modal_edicion_directa_error(
      filas_ed           = filas_ed,
      is_flores          = is_flores,
      categoria_err      = "Error de Digitación",
      detalle_err        = "Edición directa en tabla principal Datos",
      mod_val            = mod_val,
      tur_val            = tur_val,
      vlv_val            = vlv_val,
      var_val            = var_val,
      fec_lbl            = if (!is.na(fec_val)) format(fec_val, "%d/%m/%Y") else as.character(fec_raw),
      nom_val            = nom_val,
      obs_choices        = c("Actualizado por error de digitación", "Error de digitación", "Actualizado por mala evaluación", "Actualizado por duplicidad", "Actualizado por error de programación", "Fuera de fecha"),
      obs_default        = "Actualizado por error de digitación",
      permitir_ubicacion = TRUE,
      permitir_eliminar  = TRUE
    )
  })
  
  # 5. Pestaña Evaluadores: Consolidado de Errores por Evaluador
  output$tabla_evals_resumen <- renderDT({
    df <- datos_evals_resumen()
    req(df)
    
    dt <- datatable(
      df,
      rownames = FALSE,
      class = "compact stripe hover",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar evaluador:",
          searchPlaceholder = "Filtrar por nombre, DNI o líder...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ evaluadores",
          infoEmpty = "Sin evaluadores registrados",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
    
    if ("Nivel de Incidencia" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Nivel de Incidencia",
        backgroundColor = styleEqual(c("Crítico", "Alto", "Medio", "Sin errores"), c("#FEE2E2", "#FEF3C7", "#FFEDD5", "#ECFDF5")),
        color = styleEqual(c("Crítico", "Alto", "Medio", "Sin errores"), c("#991B1B", "#92400E", "#9A3412", "#065F46")),
        fontWeight = "700"
      )
    }
    
    if ("Responsable" %in% names(df)) {
      dt <- dt %>% formatStyle("Responsable", fontWeight = "600", color = "#0F172A")
    }
    
    if ("Total Incidencias" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Total Incidencias",
        fontWeight = "700",
        color = styleInterval(c(0), c("#10B981", "#DC2626"))
      )
    }
    
    if ("Corregidos en Datos" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Corregidos en Datos",
        fontWeight = "700",
        color = styleInterval(c(0), c("#64748B", "#0284C7"))
      )
    }
    
    dt
  })
  
  # 5b. Pestaña Evaluadores: Registro Histórico de Errores Originales
  output$tabla_evals_registro_originales <- renderDT({
    df_reg <- datos_registro_errores_audit()
    req(df_reg)
    
    df_disp <- if (nrow(df_reg) == 0) {
      tibble(
        `Fecha Registro` = character(),
        `Semana` = integer(),
        `Fecha Eval.` = character(),
        `DNI` = character(),
        `Evaluador` = character(),
        `Labor` = character(),
        `Ubicación` = character(),
        `Variedad` = character(),
        `Punto` = integer(),
        `Categoría Error` = character(),
        `Detalle Error Original` = character(),
        `Valores Originales` = character(),
        `Valores Corregidos` = character(),
        `Observación en Datos` = character(),
        `Estado` = character()
      )
    } else {
      df_reg %>%
        transmute(
          `Fecha Registro`         = as.character(Fecha_Hora_Registro),
          `Semana`                 = as.character(Semana),
          `Fecha Eval.`            = as.character(Fecha),
          `DNI`                    = as.character(DNI),
          `Evaluador`              = as.character(Nombres),
          `Labor`                  = as.character(Labor),
          `Ubicación`              = sprintf("M%s-T%s-V%s", Modulo, Turno, Valvula),
          `Variedad`               = as.character(VARIEDAD),
          `Punto`                  = suppressWarnings(as.integer(Punto)),
          `Categoría Error`        = as.character(Categoria_Error),
          `Detalle Error Original` = as.character(Detalle_Error_Original),
          `Valores Originales`     = as.character(Valores_Originales),
          `Valores Corregidos`     = as.character(Valores_Corregidos),
          `Observación en Datos`   = as.character(Observacion_Datos),
          `Estado`                 = as.character(Estado_Error)
        )
    }
    
    dt <- datatable(
      df_disp,
      rownames = FALSE,
      class = "compact stripe hover",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en registro de errores:",
          searchPlaceholder = "Filtrar por evaluador, categoría, válvula...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ errores originales registrados",
          infoEmpty = "Sin errores originales registrados",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
    
    if ("Evaluador" %in% names(df_disp)) {
      dt <- dt %>% formatStyle("Evaluador", fontWeight = "600", color = "#0F172A")
    }
    if ("Categoría Error" %in% names(df_disp)) {
      dt <- dt %>% formatStyle("Categoría Error", fontWeight = "700", color = "#991B1B")
    }
    if ("Observación en Datos" %in% names(df_disp)) {
      dt <- dt %>% formatStyle("Observación en Datos", fontWeight = "600", color = "#B45309")
    }
    if ("Estado" %in% names(df_disp)) {
      dt <- dt %>% formatStyle(
        "Estado",
        backgroundColor = styleEqual(
          c("Corregido en auditoría", "Registrado al consolidar", "Detectado en auditoría"),
          c("#EFF6FF", "#FFFBEB", "#FEF2F2")
        ),
        color = styleEqual(
          c("Corregido en auditoría", "Registrado al consolidar", "Detectado en auditoría"),
          c("#1D4ED8", "#B45309", "#991B1B")
        ),
        fontWeight = "700"
      )
    }
    dt
  })
  
  # 6. Pestaña Evaluadores: Ranking de Productividad (Los que más cuentan)
  output$tabla_evals_ranking <- renderDT({
    df <- datos_evals_ranking()
    req(df)
    
    dt <- datatable(
      df,
      rownames = FALSE,
      class = "compact stripe hover",
      options = list(
        pageLength = 15,
        lengthMenu = list(c(15, 25, 50, 100), c("15 filas", "25 filas", "50 filas", "100 filas")),
        autoWidth = FALSE,
        scrollX = TRUE,
        dom = '<"top"lf>rt<"bottom"ip><"clear">',
        initComplete = JS("function(settings, json) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        drawCallback = JS("function(settings) { $(this.api().table().header()).closest('.dataTables_scrollHead').find('table').css('width', '100%'); this.api().columns.adjust(); }"),
        language = list(
          search = "Buscar en ranking:",
          searchPlaceholder = "Filtrar por evaluador...",
          lengthMenu = "Mostrar _MENU_",
          info = "Mostrando _START_ a _END_ de _TOTAL_ evaluadores en ranking",
          infoEmpty = "Sin datos para ranking",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
    
    if ("Ranking" %in% names(df)) {
      dt <- dt %>% formatStyle(
        "Ranking",
        fontWeight = "700",
        color = "#0F172A"
      )
    }
    
    if ("Evaluador" %in% names(df)) {
      dt <- dt %>% formatStyle("Evaluador", fontWeight = "600", color = "#0F172A")
    }
    
    if ("Total Órganos Contados" %in% names(df)) {
      dt <- dt %>% 
        formatCurrency("Total Órganos Contados", currency = "", digits = 0, interval = 3, mark = ",") %>%
        formatStyle("Total Órganos Contados", fontWeight = "700", color = "#047857")
    }
    
    if ("Órganos Flores" %in% names(df)) {
      dt <- dt %>% formatCurrency("Órganos Flores", currency = "", digits = 0, interval = 3, mark = ",")
    }
    
    if ("Órganos Fases" %in% names(df)) {
      dt <- dt %>% formatCurrency("Órganos Fases", currency = "", digits = 0, interval = 3, mark = ",")
    }
    
    dt
  })
  
  # ----------------------------------------------------------------------------
  # EXPORTACIÓN DINÁMICA DE LA PESTAÑA ACTIVA
  # ----------------------------------------------------------------------------
  dataset_exportar_activo <- reactive({
    if (identical(rv$vista_activa, "auditoria_detallada")) {
      is_evals <- (rv_audit$labor == "evaluadores")
      if (is_evals) {
        if (rv_audit$subtab == "ranking") return(datos_evals_ranking())
        if (rv_audit$subtab == "registro_originales") return(datos_registro_errores_audit())
        return(datos_evals_resumen())
      }
      is_flores <- (rv_audit$labor == "flores")
      subtab <- rv_audit$subtab
      if (is_flores) {
        if (subtab == "datos") return(datos_flores_bd())
        if (subtab == "digitacion") return(datos_flores_digitacion_display())
        if (subtab == "mala_eval") return(datos_flores_mala_eval_display())
        if (subtab == "duplicidad") return(datos_flores_duplicados_display())
        return(datos_resumen_errores_f2_display())
      } else {
        if (subtab == "datos") return(datos_fases_bd())
        if (subtab == "digitacion") return(datos_fases_digitacion_display())
        if (subtab == "mala_eval") return(datos_fases_mala_eval_display())
        if (subtab == "duplicidad") return(datos_fases_duplicados_display())
        return(datos_resumen_errores_f2_display())
      }
    }
    
    tab <- rv$active_tab
    if (tab == "mapa") {
      res_m <- datos_mapa_evaluaciones()
      if (is.null(res_m) || nrow(res_m$valvulas) == 0) return(tibble())
      return(
        res_m$valvulas %>%
          transmute(
            Código = codigo,
            Módulo = Módulo_Sub,
            Turno = Turno,
            Válvula = Válvula,
            Variedad = Variedad,
            `Área (ha)` = Área,
            Estado = case_when(
              estado == "ok"          ~ "Evaluada a tiempo",
              estado == "fuera_fecha" ~ "Fuera de fecha / hora",
              estado == "incompleto"  ~ "Incompleta (< 2 pts)",
              estado == "faltante"    ~ "Faltante (0%)",
              estado == "no_prog"     ~ "Evaluada (No programada)",
              TRUE                    ~ "Sin programación"
            ),
            `Día` = dia_principal,
            Labores = labores,
            `Puntos Evaluados` = n_puntos,
            `Plantas Evaluadas` = plantas_eval,
            Evaluadores = evaluadores,
            `Trabajador Programado` = trabajador_prog,
            `Prom. Botón` = prom_boton,
            `Prom. Flor` = prom_flor,
            `Prom. Pequeña` = prom_peq,
            `Prom. Verde` = prom_verde,
            `Prom. Fase 1` = prom_f1,
            `Prom. Fase 2` = prom_f2,
            `Prom. Crema` = prom_crema,
            `Prom. Madura` = prom_madura,
            `Prom. Cosechable` = prom_cosechable,
            `Órganos Totales` = prom_total_organos
          )
      )
    }
    if (tab == "fuera_fecha") return(datos_fuera_fecha())
    if (tab == "validacion") {
      sub_v <- rv$validacion_subtab
      if (identical(sub_v, "sobrante")) return(datos_val_sobrante())
      if (identical(sub_v, "fuera_fecha")) return(datos_fuera_fecha())
      if (identical(sub_v, "eval_no_asignado")) return(datos_eval_no_asignado())
      if (identical(sub_v, "resumen_f1")) return(datos_resumen_errores_f1_display())
      if (identical(sub_v, "valv_futuro")) return(datos_valv_sin_prog_futuro())
      return(datos_val_faltante())
    }
    if (tab == "errores") return(datos_errores_evaluador())
    if (tab == "programacion") return(programacion_filtrada())
    if (tab == "comparar_prod" && !ES_ENTORNO_PROD) {
      res_c <- datos_comparacion_prod()
      if (is.null(res_c)) return(tibble())
      sub_t <- if (!is.null(rv_prod_ref$subtab)) rv_prod_ref$subtab else "diferencias"
      if (identical(sub_t, "faltantes")) return(res_c$df_faltantes)
      if (identical(sub_t, "sobrantes")) return(res_c$df_sobrantes)
      if (identical(sub_t, "exactos")) return(res_c$df_exactos)
      return(res_c$df_diferencias)
    }
    return(datos_tabla_datos())
  })
  
  # ----------------------------------------------------------------------------
  # OBSERVERS & MODALES DEL MAPA DE EVALUACIONES (CANVAS 2D)
  # ----------------------------------------------------------------------------
  observeEvent(input$mapa_modo_sel, {
    req(input$mapa_modo_sel)
    rv_mapa$modo <- input$mapa_modo_sel
  })
  
  observeEvent(input$mapa_labor_sel, {
    req(input$mapa_labor_sel)
    if (input$mapa_labor_sel %in% c("ambas", "Conteo de Flores", "Conteo de Fases")) {
      rv_mapa$labor <- input$mapa_labor_sel
    }
  })
  
  observeEvent(input$mapa_metrica_calor, {
    sel <- input$mapa_metrica_calor
    rv_mapa$metrica <- if (is.null(sel) || length(sel) == 0) character(0) else as.character(sel)
  }, ignoreNULL = FALSE)
  
  output$ui_mapa_toolbar <- renderUI({
    res_m <- datos_mapa_evaluaciones()
    n_unmapped <- nrow(res_m$unmapped)
    modo_act <- rv_mapa$modo
    lab_act  <- rv_mapa$labor %||% "ambas"
    
    tags$div(
      class = "ek-map-toolbar",
      tags$div(
        class = "ek-map-toolbar-left",
        tags$div(
          class = "ek-map-segmented",
          tags$button(
            type = "button",
            class = paste0("ek-map-seg-btn", if (modo_act == "auditoria") " is-active" else ""),
            onclick = "Shiny.setInputValue('mapa_modo_sel', 'auditoria', {priority:'event'});",
            "Auditoría"
          ),
          tags$button(
            type = "button",
            class = paste0("ek-map-seg-btn", if (modo_act == "dia") " is-active" else ""),
            onclick = "Shiny.setInputValue('mapa_modo_sel', 'dia', {priority:'event'});",
            "Por Día"
          ),
          tags$button(
            type = "button",
            class = paste0("ek-map-seg-btn", if (modo_act == "calor") " is-active" else ""),
            onclick = "Shiny.setInputValue('mapa_modo_sel', 'calor', {priority:'event'});",
            "Mapa de Calor"
          )
        ),
        tags$div(
          class = "ek-map-segmented ek-map-labor-seg",
          title = "Filtrar mapa de programación y evaluaciones por labor (solo Conteo y Fases)",
          tags$button(
            type = "button",
            class = paste0("ek-map-seg-btn", if (lab_act == "ambas") " is-active" else ""),
            onclick = "Shiny.setInputValue('mapa_labor_sel', 'ambas', {priority:'event'});",
            "Conteo + Fases"
          ),
          tags$button(
            type = "button",
            class = paste0("ek-map-seg-btn", if (lab_act == "Conteo de Flores") " is-active" else ""),
            onclick = "Shiny.setInputValue('mapa_labor_sel', 'Conteo de Flores', {priority:'event'});",
            "Conteo"
          ),
          tags$button(
            type = "button",
            class = paste0("ek-map-seg-btn", if (lab_act == "Conteo de Fases") " is-active" else ""),
            onclick = "Shiny.setInputValue('mapa_labor_sel', 'Conteo de Fases', {priority:'event'});",
            "Fases"
          )
        ),
        if (modo_act == "calor") {
          tags$div(
            class = "ek-map-metric-wrap",
            selectizeInput(
              "mapa_metrica_calor",
              label = NULL,
              choices = metricas_mapa_choices,
              selected = isolate(rv_mapa$metrica),
              multiple = TRUE,
              width = "100%",
              options = list(
                plugins = list("remove_button"),
                placeholder = "Selecciona 1 o más fases...",
                closeAfterSelect = FALSE
              )
            )
          )
        }
      ),
      tags$div(
        class = "ek-map-toolbar-right",
        if (n_unmapped > 0) {
          actionButton(
            "btn_ver_valvulas_sin_mapa",
            label = sprintf("%d sin polígono", n_unmapped),
            class = "ek-map-unmapped-pill",
            title = "Ver válvulas evaluadas que aún no tienen polígono en el KMZ"
          )
        },
        tags$span(
          class = "ek-map-hint-text",
          "Haz clic en cualquier válvula para ver detalle y tendencia"
        )
      )
    )
  })
  
  output$ui_mapa_side_panel <- renderUI({
    res_m      <- datos_mapa_evaluaciones()
    df_ev_res  <- res_m$resumen_eval
    df_dia_res <- res_m$resumen_dia
    k_m        <- res_m$kpis
    
    mk_pct_bar_s <- function(pct_val, color_fill = "#10B981") {
      w_pct <- max(0, min(100, as.numeric(pct_val)))
      tags$div(
        class = "ek-map-pct-cell is-compact",
        tags$span(class = "ek-map-pct-txt", sprintf("%.1f%%", w_pct)),
        tags$div(
          class = "ek-map-pct-track",
          tags$div(class = "ek-map-pct-fill", style = sprintf("width:%.1f%%; background:%s;", w_pct, color_fill))
        )
      )
    }
    
    tabla_eval_ui <- if (!is.null(df_ev_res) && nrow(df_ev_res) > 0) {
      tags$div(
        class = "ek-map-table-wrap",
        tags$table(
          class = "ek-map-analytics-table is-dense",
          tags$thead(
            tags$tr(
              tags$th("Evaluación"),
              tags$th(class = "is-num", "Prog."),
              tags$th(class = "is-num", "Eval."),
              tags$th("Cumpl."),
              tags$th(class = "is-num", "Jorn."),
              tags$th(class = "is-num", "Plantas"),
              tags$th(class = "is-num", "Pl/Válv"),
              tags$th(class = "is-num", "Pl/Jorn")
            )
          ),
          tags$tbody(
            lapply(seq_len(nrow(df_ev_res)), function(i) {
              r <- df_ev_res[i, ]
              es_tot <- identical(r$Evaluacion, "Total Consolidado")
              c_bar <- if (r$cumplimiento_pct >= 95) "#10B981" else if (r$cumplimiento_pct >= 75) "#F59E0B" else "#EF4444"
              dot_c <- if (r$Evaluacion == "Conteo de Flores") "#0284C7" else if (r$Evaluacion == "Conteo de Fases") "#7C3AED" else "#09090B"
              lbl_ev <- if (r$Evaluacion == "Conteo de Flores") "Conteo" else if (r$Evaluacion == "Conteo de Fases") "Fases" else "Total"
              tags$tr(
                class = if (es_tot) "is-total-row" else NULL,
                tags$td(
                  tags$span(class = "ek-map-lab-dot", style = sprintf("background:%s;", dot_c)),
                  lbl_ev
                ),
                tags$td(class = "is-num", format(r$valv_prog, big.mark = ",")),
                tags$td(class = "is-num", format(r$valv_eval, big.mark = ",")),
                tags$td(mk_pct_bar_s(r$cumplimiento_pct, c_bar)),
                tags$td(class = "is-num is-strong", format(r$jornales, big.mark = ",")),
                tags$td(class = "is-num", format(r$plantas, big.mark = ",")),
                tags$td(class = "is-num", sprintf("%.1f", r$plantas_por_valvula)),
                tags$td(class = "is-num is-strong", sprintf("%.1f", r$plantas_por_jornal))
              )
            })
          )
        )
      )
    } else {
      tags$div(class = "ek-map-analytics-empty", "Sin registros de Conteo o Fases para los filtros seleccionados.")
    }
    
    tabla_dia_ui <- if (!is.null(df_dia_res) && nrow(df_dia_res) > 0) {
      tags$div(
        class = "ek-map-table-wrap",
        tags$table(
          class = "ek-map-analytics-table is-dense",
          tags$thead(
            tags$tr(
              tags$th("Día"),
              tags$th(class = "is-num", "Jorn."),
              tags$th(class = "is-num", "Prog."),
              tags$th(class = "is-num", "Eval."),
              tags$th("Cumpl."),
              tags$th(class = "is-num", "Plantas"),
              tags$th(class = "is-num", "Pl/Válv"),
              tags$th(class = "is-num", "Pl/Jorn"),
              tags$th("Frec. Acum.")
            )
          ),
          tags$tbody(
            c(
              lapply(seq_len(nrow(df_dia_res)), function(i) {
                r <- df_dia_res[i, ]
                c_bar <- if (r$cumplimiento_pct >= 95) "#10B981" else if (r$cumplimiento_pct >= 75) "#F59E0B" else "#EF4444"
                tags$tr(
                  tags$td(class = "is-strong", r$Dia),
                  tags$td(class = "is-num is-strong", format(r$jornales, big.mark = ",")),
                  tags$td(class = "is-num", format(r$valv_prog, big.mark = ",")),
                  tags$td(class = "is-num", format(r$valv_eval, big.mark = ",")),
                  tags$td(mk_pct_bar_s(r$cumplimiento_pct, c_bar)),
                  tags$td(class = "is-num", format(r$plantas, big.mark = ",")),
                  tags$td(class = "is-num", sprintf("%.1f", r$plantas_por_valvula)),
                  tags$td(class = "is-num", sprintf("%.1f", r$plantas_por_jornal)),
                  tags$td(
                    tags$div(
                      class = "ek-map-frec-cell",
                      tags$span(class = "ek-map-frec-val", sprintf("%s (%.0f%%)", format(r$frec_acum_valv, big.mark = ","), r$frec_acum_pct))
                    )
                  )
                )
              }),
              list(
                tags$tr(
                  class = "is-total-row",
                  tags$td("Total/Prom."),
                  tags$td(class = "is-num is-strong", sprintf("%s (%.1f)", format(k_m$jornales_total, big.mark = ","), k_m$jornales_por_dia)),
                  tags$td(class = "is-num", format(sum(df_dia_res$valv_prog, na.rm = TRUE), big.mark = ",")),
                  tags$td(class = "is-num", format(sum(df_dia_res$valv_eval, na.rm = TRUE), big.mark = ",")),
                  tags$td(mk_pct_bar_s(k_m$cumplimiento_pct, if (k_m$cumplimiento_pct >= 95) "#10B981" else if (k_m$cumplimiento_pct >= 75) "#F59E0B" else "#EF4444")),
                  tags$td(class = "is-num is-strong", format(k_m$plantas_total, big.mark = ",")),
                  tags$td(class = "is-num", sprintf("%.1f", k_m$plantas_por_valvula)),
                  tags$td(class = "is-num is-strong", sprintf("%.1f", k_m$plantas_por_jornal)),
                  tags$td(class = "is-num is-strong", sprintf("%.1f%%", k_m$frec_acum_max_pct))
                )
              )
            )
          )
        )
      )
    } else {
      tags$div(class = "ek-map-analytics-empty", "Sin avance diario disponible en el filtro actual.")
    }
    
    tags$div(
      class = "ek-map-side-stack",
      tags$div(
        class = "ek-map-analytics-card",
        tags$div(
          class = "ek-map-analytics-head",
          tags$div(
            tags$span(class = "ek-map-analytics-title", "Indicadores por Evaluación"),
            tags$span(class = "ek-map-analytics-sub", "Jornales, plantas, rendimiento y cumplimiento")
          )
        ),
        tabla_eval_ui
      ),
      tags$div(
        class = "ek-map-analytics-card",
        tags$div(
          class = "ek-map-analytics-head",
          tags$div(
            tags$span(class = "ek-map-analytics-title", "Jornales por Día & Frecuencia Acumulada"),
            tags$span(class = "ek-map-analytics-sub", "Barras: jornales diarios · Curva: avance acumulado (%)")
          )
        ),
        plotlyOutput("plot_mapa_diario_frec", height = "185px")
      ),
      tags$div(
        class = "ek-map-analytics-card ek-map-chart-card-fill",
        tags$div(
          class = "ek-map-analytics-head",
          tags$div(
            tags$span(class = "ek-map-analytics-title", "Avance Diario · Jornales y Frecuencia Acumulada"),
            tags$span(class = "ek-map-analytics-sub", "Desglose diario: jornales/día, plantas, ratios y frecuencia acumulada")
          )
        ),
        tabla_dia_ui
      )
    )
  })
  
  output$ui_mapa_analytics_panel <- renderUI({
    res_m <- datos_mapa_evaluaciones()
    df_dia_res <- res_m$resumen_dia
    k_m        <- res_m$kpis
    
    mk_pct_bar <- function(pct_val, color_fill = "#10B981") {
      w_pct <- max(0, min(100, as.numeric(pct_val)))
      tags$div(
        class = "ek-map-pct-cell",
        tags$span(class = "ek-map-pct-txt", sprintf("%.1f%%", w_pct)),
        tags$div(
          class = "ek-map-pct-track",
          tags$div(class = "ek-map-pct-fill", style = sprintf("width:%.1f%%; background:%s;", w_pct, color_fill))
        )
      )
    }
    
    tabla_dia_mapa_ui <- if (!is.null(df_dia_res) && nrow(df_dia_res) > 0) {
      tags$div(
        class = "ek-map-table-wrap",
        tags$table(
          class = "ek-map-analytics-table",
          tags$thead(
            tags$tr(
              tags$th("Día"),
              tags$th(class = "is-num", "Jornales"),
              tags$th(class = "is-num", "Válv. Prog."),
              tags$th(class = "is-num", "Válv. Eval."),
              tags$th("Cumplimiento"),
              tags$th(class = "is-num", "Plantas"),
              tags$th(class = "is-num", "Pl / Válv."),
              tags$th(class = "is-num", "Pl / Jornal"),
              tags$th("Frec. Acum.")
            )
          ),
          tags$tbody(
            c(
              lapply(seq_len(nrow(df_dia_res)), function(i) {
                r <- df_dia_res[i, ]
                c_bar <- if (r$cumplimiento_pct >= 95) "#10B981" else if (r$cumplimiento_pct >= 75) "#F59E0B" else "#EF4444"
                tags$tr(
                  tags$td(class = "is-strong", r$Dia),
                  tags$td(class = "is-num is-strong", format(r$jornales, big.mark = ",")),
                  tags$td(class = "is-num", format(r$valv_prog, big.mark = ",")),
                  tags$td(class = "is-num", format(r$valv_eval, big.mark = ",")),
                  tags$td(mk_pct_bar(r$cumplimiento_pct, c_bar)),
                  tags$td(class = "is-num", format(r$plantas, big.mark = ",")),
                  tags$td(class = "is-num", sprintf("%.1f", r$plantas_por_valvula)),
                  tags$td(class = "is-num", sprintf("%.1f", r$plantas_por_jornal)),
                  tags$td(
                    tags$div(
                      class = "ek-map-frec-cell",
                      tags$span(class = "ek-map-frec-val", sprintf("%s (%.1f%%)", format(r$frec_acum_valv, big.mark = ","), r$frec_acum_pct))
                    )
                  )
                )
              }),
              list(
                tags$tr(
                  class = "is-total-row",
                  tags$td("Total / Prom."),
                  tags$td(class = "is-num is-strong", sprintf("%s (%.1f/día)", format(k_m$jornales_total, big.mark = ","), k_m$jornales_por_dia)),
                  tags$td(class = "is-num", format(sum(df_dia_res$valv_prog, na.rm = TRUE), big.mark = ",")),
                  tags$td(class = "is-num", format(sum(df_dia_res$valv_eval, na.rm = TRUE), big.mark = ",")),
                  tags$td(mk_pct_bar(k_m$cumplimiento_pct, if (k_m$cumplimiento_pct >= 95) "#10B981" else if (k_m$cumplimiento_pct >= 75) "#F59E0B" else "#EF4444")),
                  tags$td(class = "is-num is-strong", format(k_m$plantas_total, big.mark = ",")),
                  tags$td(class = "is-num", sprintf("%.1f", k_m$plantas_por_valvula)),
                  tags$td(class = "is-num is-strong", sprintf("%.1f", k_m$plantas_por_jornal)),
                  tags$td(class = "is-num is-strong", sprintf("%.1f%%", k_m$frec_acum_max_pct))
                )
              )
            )
          )
        )
      )
    } else {
      tags$div(class = "ek-map-analytics-empty", "Sin avance diario disponible en el filtro actual.")
    }
    
    tags$div(
      class = "ek-map-analytics-panel",
      tags$div(
        class = "ek-map-analytics-card",
        tags$div(
          class = "ek-map-analytics-head",
          tags$div(
            tags$span(class = "ek-map-analytics-title", "Avance Diario · Jornales, Plantas y Frecuencia Acumulada"),
            tags$span(class = "ek-map-analytics-sub", "Desglose por día: jornales/día, válvulas, cumplimiento, plantas y frecuencia acumulada")
          )
        ),
        tabla_dia_mapa_ui
      )
    )
  })
  
  output$plot_mapa_diario_frec <- renderPlotly({
    res_m <- datos_mapa_evaluaciones()
    df_d  <- res_m$resumen_dia
    if (is.null(df_d) || nrow(df_d) == 0) {
      return(plotly_empty() %>% layout(title = list(text = "Sin avance diario en el filtro actual", font = list(size = 12, color = "#64748B"))))
    }
    
    hover_txt <- sprintf(
      "<b>%s</b><br>Jornales: <b>%s</b><br>Plantas: <b>%s</b> (%.1f pl/jornal)<br>Válvulas: <b>%s</b> / %s (Cumpl. %.1f%%)<br>Frec. Acum.: <b>%.1f%%</b> (%s válv.)",
      df_d$Dia,
      format(df_d$jornales, big.mark = ","),
      format(df_d$plantas, big.mark = ","),
      df_d$plantas_por_jornal,
      format(df_d$valv_eval, big.mark = ","),
      format(df_d$valv_prog, big.mark = ","),
      df_d$cumplimiento_pct,
      df_d$frec_acum_pct,
      format(df_d$frec_acum_valv, big.mark = ",")
    )
    
    max_j <- max(c(df_d$jornales, 1), na.rm = TRUE)
    plot_ly(df_d, x = ~Dia) %>%
      add_bars(
        y = ~jornales,
        name = "Jornales / día",
        marker = list(color = "#0EA5E9", line = list(color = "#0284C7", width = 1)),
        text = ~jornales,
        textposition = "outside",
        textfont = list(size = 10.5, color = "#0F172A"),
        hovertext = hover_txt,
        hoverinfo = "text"
      ) %>%
      add_trace(
        y = ~frec_acum_pct,
        name = "Frec. Acum. (%)",
        type = "scatter",
        mode = "lines+markers+text",
        yaxis = "y2",
        line = list(color = "#10B981", width = 2.5),
        marker = list(size = 7, color = "#10B981", line = list(color = "#ffffff", width = 1.5)),
        text = ~paste0(round(frec_acum_pct, 0), "%"),
        textposition = "top center",
        textfont = list(size = 10, color = "#047857"),
        hovertext = hover_txt,
        hoverinfo = "text"
      ) %>%
      layout(
        margin = list(l = 38, r = 44, t = 28, b = 26),
        xaxis = list(title = "", categoryorder = "array", categoryarray = df_d$Dia, tickfont = list(size = 10.5)),
        yaxis = list(title = "Jornales", titlefont = list(size = 10.5, color = "#475569"), tickfont = list(size = 10), gridcolor = "#F1F5F9", range = c(0, max_j * 1.32)),
        yaxis2 = list(title = "Frec. Acum.", overlaying = "y", side = "right", range = c(0, 122), ticksuffix = "%", titlefont = list(size = 10.5, color = "#047857"), tickfont = list(size = 10, color = "#047857"), showgrid = FALSE),
        legend = list(orientation = "h", x = 0, y = 1.22, font = list(size = 10.5)),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })
  
  observe({
    req(identical(rv$vista_activa, "general"))
    req(identical(rv$active_tab, "mapa"))
    
    res_m <- datos_mapa_evaluaciones()
    modo_act <- rv_mapa$modo
    met_keys <- as.character(rv_mapa$metrica)
    met_keys <- met_keys[!is.na(met_keys) & nzchar(met_keys)]
    
    etiquetas_cortas_mapa <- c(
      "Total_Organos"        = "Órganos Totales",
      "Botones Florales"     = "Botones",
      "Flores"               = "Flores",
      "Total_Floral"         = "Total Floral",
      "Bayas Pequeñas"       = "B. Pequeñas",
      "Bayas Grandes Verdes" = "B. Verdes",
      "Fase 1"               = "Fase 1",
      "Fase 2"               = "Fase 2",
      "Bayas Cremas"         = "B. Cremas",
      "Bayas Maduras"        = "B. Maduras",
      "Bayas Cosechables"    = "B. Cosech.",
      "Yemas Hinchadas"      = "Yemas",
      "Plantas_Eval"         = "Plantas",
      "N_Puntos"             = "N° Puntos"
    )
    
    if (length(met_keys) == 0) {
      met_lbl <- "Sin fases seleccionadas"
    } else if (length(met_keys) == 1) {
      lbl1 <- names(metricas_mapa_choices)[match(met_keys[1], metricas_mapa_choices)]
      met_lbl <- if (!is.na(lbl1)) lbl1 else met_keys[1]
    } else {
      cortos <- unname(ifelse(met_keys %in% names(etiquetas_cortas_mapa), etiquetas_cortas_mapa[met_keys], met_keys))
      if (length(cortos) <= 3) {
        met_lbl <- paste(cortos, collapse = " + ")
      } else {
        met_lbl <- sprintf("%s + %s (+%d fases)", cortos[1], cortos[2], length(cortos) - 2L)
      }
    }
    
    df_v <- res_m$valvulas
    max_val <- 1
    
    obtener_vec_metrica <- function(df_in, key) {
      vec <- switch(
        key,
        "Total_Organos"        = df_in$prom_total_organos,
        "Botones Florales"     = df_in$prom_boton,
        "Flores"               = df_in$prom_flor,
        "Total_Floral"         = df_in$prom_total_floral,
        "Bayas Pequeñas"       = df_in$prom_peq,
        "Bayas Grandes Verdes" = df_in$prom_verde,
        "Fase 1"               = df_in$prom_f1,
        "Fase 2"               = df_in$prom_f2,
        "Bayas Cremas"         = df_in$prom_crema,
        "Bayas Maduras"        = df_in$prom_madura,
        "Bayas Cosechables"    = df_in$prom_cosechable,
        "Yemas Hinchadas"      = df_in$prom_yema,
        "Plantas_Eval"         = as.numeric(df_in$plantas_eval),
        "N_Puntos"             = as.numeric(df_in$n_puntos),
        rep(0, nrow(df_in))
      )
      v_num <- suppressWarnings(as.numeric(vec))
      v_num[is.na(v_num) | is.nan(v_num)] <- 0
      v_num
    }
    
    if (!is.null(df_v) && nrow(df_v) > 0) {
      if (length(met_keys) == 0) {
        metrica_vec <- rep(0, nrow(df_v))
      } else {
        metrica_vec <- Reduce(`+`, lapply(met_keys, function(k) obtener_vec_metrica(df_v, k)))
      }
      df_v$metrica_val <- coalesce(as.numeric(metrica_vec), 0)
      vals_pos <- df_v$metrica_val[df_v$n_puntos > 0 & df_v$metrica_val > 0]
      if (length(vals_pos) > 0) {
        q95 <- as.numeric(stats::quantile(vals_pos, probs = 0.95, na.rm = TRUE))
        max_val <- if (!is.na(q95) && q95 > 0) round(q95, 2) else max(vals_pos, na.rm = TRUE)
      }
      
      payload_valvs <- df_v %>%
        select(id, codigo_norm, estado, dia_principal, labores, evaluadores, trabajador_prog,
               n_puntos, plantas_eval, prom_boton, prom_flor, prom_madura, prom_cosechable, prom_total_organos, metrica_val)
    } else {
      payload_valvs <- tibble()
    }
    
    session$sendCustomMessage("actualizar_mapa_conteo", list(
      modo          = modo_act,
      metrica_label = met_lbl,
      max_val       = max_val,
      ids_filtrados = if (length(res_m$ids_filtrados) > 0) as.list(res_m$ids_filtrados) else list(),
      valvulas      = payload_valvs,
      auto_center   = FALSE
    ))
  })
  
  # Modal de detalle de válvula al hacer clic en el mapa 2D
  observeEvent(input$mapa_valvula_click, {
    info <- input$mapa_valvula_click
    req(info, info$id)
    rv_mapa$valvula_click <- info
    
    df_c_filt <- tryCatch(datos_filtrados(), error = function(e) tibble())
    df_p_filt <- tryCatch(programacion_filtrada(), error = function(e) tibble())
    lab_sel_m <- rv_mapa$labor %||% "ambas"
    lab_ok_m  <- if (lab_sel_m %in% c("Conteo de Flores", "Conteo de Fases")) lab_sel_m else c("Conteo de Flores", "Conteo de Fases")
    if (!is.null(df_p_filt) && nrow(df_p_filt) > 0 && "Labor" %in% names(df_p_filt)) {
      df_p_filt <- df_p_filt %>% filter(Labor %in% lab_ok_m)
    }
    if (!is.null(df_c_filt) && nrow(df_c_filt) > 0 && "Evaluación" %in% names(df_c_filt)) {
      df_c_filt <- df_c_filt %>% filter(`Evaluación` %in% lab_ok_m)
    }
    res_m     <- datos_mapa_evaluaciones()
    
    fila_res <- if (!is.null(res_m$valvulas) && nrow(res_m$valvulas) > 0) {
      res_m$valvulas %>% filter(id == info$id) %>% slice(1)
    } else tibble()
    
    # Filtrar puntos evaluados exactos de esta válvula
    pts_valv <- tibble()
    if (!is.null(df_c_filt) && nrow(df_c_filt) > 0) {
      col_mod <- if ("Modulo" %in% names(df_c_filt)) "Modulo" else names(df_c_filt)[grepl("^modul", names(df_c_filt), ignore.case = TRUE)][1]
      col_tur <- if ("Turno" %in% names(df_c_filt)) "Turno" else names(df_c_filt)[grepl("^turno", names(df_c_filt), ignore.case = TRUE)][1]
      col_val <- if ("Valvula" %in% names(df_c_filt)) "Valvula" else names(df_c_filt)[grepl("^valv", names(df_c_filt), ignore.case = TRUE)][1]
      ids_c   <- resolver_id_mapa(df_c_filt[[col_mod]], df_c_filt[[col_tur]], df_c_filt[[col_val]])
      pts_valv <- df_c_filt[which(ids_c == info$id), , drop = FALSE]
    }
    
    # Programación de esta válvula
    prog_valv <- tibble()
    if (!is.null(df_p_filt) && nrow(df_p_filt) > 0) {
      ids_p <- resolver_id_mapa(df_p_filt$Modulo, df_p_filt$Turno, df_p_filt$Valvula)
      prog_valv <- df_p_filt[which(ids_p == info$id), , drop = FALSE]
    }
    
    st_key <- if (nrow(fila_res) > 0) fila_res$estado[1] else "sin_actividad"
    st_map <- list(
      ok           = list(txt = "Evaluada a tiempo",       bg = "#ECFDF5", col = "#047857", brd = "#A7F3D0"),
      fuera_fecha  = list(txt = "Fuera de fecha / hora",   bg = "#FFFBEB", col = "#B45309", brd = "#FDE68A"),
      incompleto   = list(txt = "Incompleta (< 2 pts)",     bg = "#FFF7ED", col = "#C2410C", brd = "#FDBA74"),
      faltante     = list(txt = "Faltante (0% ejecutada)", bg = "#FEF2F2", col = "#B91C1C", brd = "#FECACA"),
      no_prog      = list(txt = "Evaluada (No programada)", bg = "#F5F3FF", col = "#6D28D9", brd = "#DDD6FE"),
      sin_actividad = list(txt = "Sin programación",       bg = "#F1F5F9", col = "#475569", brd = "#CBD5E1")
    )
    st_ui <- st_map[[st_key]] %||% st_map$sin_actividad
    
    n_pts   <- nrow(pts_valv)
    p_bot   <- if (nrow(fila_res) > 0) round(coalesce(fila_res$prom_boton[1], 0), 2) else 0
    p_flor  <- if (nrow(fila_res) > 0) round(coalesce(fila_res$prom_flor[1], 0), 2) else 0
    p_mad   <- if (nrow(fila_res) > 0) round(coalesce(fila_res$prom_madura[1], 0), 2) else 0
    p_org   <- if (nrow(fila_res) > 0) round(coalesce(fila_res$prom_total_organos[1], 0), 2) else 0
    
    eval_txt <- if (n_pts > 0 && "Nombres" %in% names(pts_valv)) paste(unique(na.omit(trimws(as.character(pts_valv$Nombres)))), collapse = ", ") else "Sin registro"
    prog_txt <- if (nrow(prog_valv) > 0) paste0(paste(unique(na.omit(prog_valv$Trabajador)), collapse = ", "), " (", paste(unique(na.omit(prog_valv$Dia_Programado)), collapse = "/"), ")") else "No programada en filtro actual"
    
    tabla_pts_ui <- if (n_pts > 0) {
      cols_show <- intersect(
        c("Fecha de Evaluación", "Fecha de Subida", "Nombres", "Evaluación", "Punto",
          "Yemas Hinchadas", "Botones Florales", "Flores", "Bayas Pequeñas",
          "Bayas Grandes Verdes", "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras", "Bayas Cosechables"),
        names(pts_valv)
      )
      df_disp <- pts_valv[, cols_show, drop = FALSE]
      tags$div(
        style = "overflow-x: auto; border: 1px solid var(--border-subtle); border-radius: 10px;",
        tags$table(
          class = "dig-modal-mini-table",
          style = "width: 100%; border-collapse: collapse; font-size: 11.5px;",
          tags$thead(
            tags$tr(lapply(names(df_disp), function(cn) tags$th(cn)))
          ),
          tags$tbody(
            lapply(seq_len(nrow(df_disp)), function(i) {
              tags$tr(lapply(names(df_disp), function(cn) {
                val <- df_disp[[cn]][i]
                if (cn == "Punto") {
                  tags$td(tags$span(class = paste0("dig-pto-chip pto-", val), paste0("P", val)))
                } else {
                  tags$td(if (is.na(val)) "—" else as.character(val))
                }
              }))
            })
          )
        )
      )
    } else {
      tags$div(
        style = "padding: 16px; text-align: center; background: #F8FAFC; border: 1px dashed var(--border-strong); border-radius: 10px; color: var(--text-muted); font-size: 12.5px;",
        "No existen puntos de evaluación registrados en esta válvula para los filtros activos."
      )
    }
    
    showModal(modalDialog(
      title = tags$div(
        style = "display: flex; align-items: center; justify-content: space-between; gap: 12px; width: 100%;",
        tags$div(
          style = "display: flex; align-items: center; gap: 10px;",
          tags$span(style = "font-size: 16px; font-weight: 700; color: #0F172A;", info$codigo),
          tags$span(style = "font-size: 12px; font-weight: 600; color: #64748B;", paste0(info$variedad, " • Mód. ", info$modulo_sub, " • T", info$turno, " • ", info$area, " ha"))
        ),
        tags$span(
          style = sprintf("padding: 3px 10px; border-radius: 99px; font-size: 11px; font-weight: 700; background:%s; color:%s; border:1px solid %s;", st_ui$bg, st_ui$col, st_ui$brd),
          st_ui$txt
        )
      ),
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Cerrar"),
      
      tags$div(
        class = "ek-valve-info-banner",
        tags$div(tags$span(style = "color: var(--text-muted);", "Programado: "), tags$strong(prog_txt)),
        tags$div(tags$span(style = "color: var(--text-muted);", "Evaluador real: "), tags$strong(eval_txt))
      ),
      tags$div(
        class = "ek-valve-modal-grid",
        tags$div(class = "ek-valve-kpi", tags$div(class = "ek-valve-kpi-lbl", "Órganos / pl"), tags$div(class = "ek-valve-kpi-val", p_org)),
        tags$div(class = "ek-valve-kpi", tags$div(class = "ek-valve-kpi-lbl", "Botones / pl"), tags$div(class = "ek-valve-kpi-val", style = "color:#0284C7;", p_bot)),
        tags$div(class = "ek-valve-kpi", tags$div(class = "ek-valve-kpi-lbl", "Flores / pl"), tags$div(class = "ek-valve-kpi-val", style = "color:#7C3AED;", p_flor)),
        tags$div(class = "ek-valve-kpi", tags$div(class = "ek-valve-kpi-lbl", "Maduras / pl"), tags$div(class = "ek-valve-kpi-val", style = "color:#059669;", p_mad))
      ),
      tags$div(class = "ek-valve-section-title", "Detalle por Punto Evaluado (Filtro Activo)"),
      tabla_pts_ui,
      tags$div(class = "ek-valve-section-title", style = "margin-top: 16px;", "Tendencia Histórica Semanal de la Válvula (Campaña 2026)"),
      plotlyOutput("plot_modal_mapa_valvula", height = "250px")
    ))
  })
  
  output$plot_modal_mapa_valvula <- renderPlotly({
    info <- rv_mapa$valvula_click
    req(info, info$id)
    df_all <- conteo_consolidado_activo()
    req(df_all, nrow(df_all) > 0)
    
    col_mod <- if ("Modulo" %in% names(df_all)) "Modulo" else names(df_all)[grepl("^modul", names(df_all), ignore.case = TRUE)][1]
    col_tur <- if ("Turno" %in% names(df_all)) "Turno" else names(df_all)[grepl("^turno", names(df_all), ignore.case = TRUE)][1]
    col_val <- if ("Valvula" %in% names(df_all)) "Valvula" else names(df_all)[grepl("^valv", names(df_all), ignore.case = TRUE)][1]
    
    ids_all <- resolver_id_mapa(df_all[[col_mod]], df_all[[col_tur]], df_all[[col_val]])
    df_v <- df_all[which(ids_all == info$id), , drop = FALSE]
    if (nrow(df_v) == 0 || !"Semana_Num" %in% names(df_v)) {
      return(plotly_empty() %>% layout(title = list(text = "Sin histórico suficiente para esta válvula", font = list(size = 12, color = "#64748B"))))
    }
    
    col_m_h <- intersect(c("Muestra", "Muestras"), names(df_v))[1]
    col_l_h <- if ("Evaluación" %in% names(df_v)) "Evaluación" else names(df_v)[grepl("^evalua", names(df_v), ignore.case = TRUE)][1]
    df_v$.mues_h <- if (!is.na(col_m_h)) suppressWarnings(as.numeric(df_v[[col_m_h]])) else rep(1, nrow(df_v))
    df_v$.mues_h[is.na(df_v$.mues_h) | df_v$.mues_h <= 0] <- 0
    df_v$.lab_h  <- if (!is.na(col_l_h)) as.character(df_v[[col_l_h]]) else ""
    
    calc_pl_h <- function(v, m, mask) {
      if (!any(mask)) return(0)
      mt <- sum(m[mask], na.rm = TRUE)
      if (is.na(mt) || mt <= 0) return(0)
      round(sum(suppressWarnings(as.numeric(v[mask])), na.rm = TRUE) / mt, 2)
    }
    
    serie <- df_v %>%
      group_by(Semana = as.integer(Semana_Num)) %>%
      summarise(
        Botones = calc_pl_h(`Botones Florales`, .mues_h, grepl("flor", .lab_h, ignore.case = TRUE)),
        Flores  = calc_pl_h(Flores,             .mues_h, grepl("flor", .lab_h, ignore.case = TRUE)),
        Maduras = calc_pl_h(`Bayas Maduras`,    .mues_h, grepl("fase", .lab_h, ignore.case = TRUE)),
        Puntos  = n(),
        .groups = "drop"
      ) %>%
      arrange(Semana) %>%
      mutate(across(c(Botones, Flores, Maduras), ~ ifelse(is.nan(.x) | is.na(.x), 0, .x)))
    
    plot_ly(serie, x = ~paste0("S", Semana)) %>%
      add_trace(y = ~Botones, name = "Botones/pl", type = "scatter", mode = "lines+markers",
                line = list(color = "#0284C7", width = 2.2), marker = list(size = 6, color = "#0284C7")) %>%
      add_trace(y = ~Flores, name = "Flores/pl", type = "scatter", mode = "lines+markers",
                line = list(color = "#7C3AED", width = 2.2), marker = list(size = 6, color = "#7C3AED")) %>%
      add_trace(y = ~Maduras, name = "Maduras/pl", type = "scatter", mode = "lines+markers",
                line = list(color = "#10B981", width = 2.2), marker = list(size = 6, color = "#10B981")) %>%
      layout(
        margin = list(l = 42, r = 16, t = 14, b = 36),
        xaxis = list(title = "", categoryorder = "array", categoryarray = paste0("S", serie$Semana), tickfont = list(size = 11)),
        yaxis = list(title = "Órganos / planta", tickfont = list(size = 11), gridcolor = "#F1F5F9"),
        legend = list(orientation = "h", x = 0, y = 1.12, font = list(size = 11)),
        hovermode = "x unified",
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })
  
  # Modal de válvulas evaluadas sin polígono en el plano 2D
  observeEvent(input$btn_ver_valvulas_sin_mapa, {
    res_m <- datos_mapa_evaluaciones()
    df_u <- res_m$unmapped
    showModal(modalDialog(
      title = "Válvulas evaluadas sin polígono en el Mapa 2D",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Cerrar"),
      tags$p(style = "font-size: 12.5px; color: var(--text-muted); margin-bottom: 12px;",
             "Estas válvulas tienen evaluaciones registradas en los filtros activos, pero aún no cuentan con polígono dibujado en valvulas_normalizadas.rds (por ejemplo, ampliación de Módulo 9)."),
      DTOutput("tabla_valvulas_sin_mapa")
    ))
  })
  
  output$tabla_valvulas_sin_mapa <- renderDT({
    res_m <- datos_mapa_evaluaciones()
    datatable(
      res_m$unmapped,
      rownames = FALSE,
      options = list(pageLength = 12, dom = "tip", scrollX = TRUE)
    )
  })
  
  nombre_exportar_activo <- function() {
    base <- if (!is.null(rv$filename)) tools::file_path_sans_ext(rv$filename) else "conteo"
    sufijo <- if (identical(rv$vista_activa, "auditoria_detallada")) {
      paste0("auditoria_", rv_audit$labor, "_", rv_audit$subtab)
    } else if (identical(rv$active_tab, "validacion")) {
      paste0("validacion_", coalesce(rv$validacion_subtab, "faltante"))
    } else {
      rv$active_tab
    }
    paste0(base, "_", sufijo, "_", format(Sys.time(), "%Y%m%d_%H%M"))
  }
  
  output$btn_export_excel <- downloadHandler(
    filename = function() paste0(nombre_exportar_activo(), ".xlsx"),
    content = function(file) {
      req(dataset_exportar_activo())
      writexl::write_xlsx(dataset_exportar_activo(), path = file)
    }
  )
  
  output$btn_export_csv <- downloadHandler(
    filename = function() paste0(nombre_exportar_activo(), ".csv"),
    content = function(file) {
      req(dataset_exportar_activo())
      write.csv2(dataset_exportar_activo(), file = file, row.names = FALSE, na = "")
    }
  )
}

# ------------------------------------------------------------------------------
# APP LAUNCH (En Windows local fija puerto 7868 para coincidir con Google OAuth)
# ------------------------------------------------------------------------------
app_opts <- if (interactive() && identical(.Platform$OS.type, "windows")) {
  list(port = 7868L, host = "127.0.0.1")
} else {
  list()
}
shinyApp(ui = ui, server = server, options = app_opts)
