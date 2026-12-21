# ==============================================================================
# PROGRAMACIONES_ENGINE.R
# Motor de consolidación y sincronización de programaciones de personal
# Proyecciones ACP - Arándano Campaña 26-27
# Incluye extracción de Día de Asignación por Color de Celda y Leyenda
# ==============================================================================

library(readxl)
library(dplyr)
library(tidyr)
library(lubridate)
library(tidyxl)
library(openxlsx)
# Nota: se usa httr:: de forma explícita para no enmascarar plotly::config()

# ==============================================================================
# CONFIGURACIÓN MAESTRA DE ENTORNO (TEST vs PRODUCCIÓN) Y SHINYAPPS.IO
# Para pasar a producción sin editar código: definir variable de entorno CONTEO_ENV="produccion"
# ==============================================================================
ENTORNO_CONTEO <- {
  env_v <- tolower(trimws(Sys.getenv("CONTEO_ENV", unset = "test")))
  if (env_v %in% c("produccion", "prod")) "produccion" else "test"
}

ES_ENTORNO_PROD         <- identical(tolower(trimws(ENTORNO_CONTEO)), "produccion")
ETIQUETA_ENTORNO_CONTEO <- if (ES_ENTORNO_PROD) "PRODUCCIÓN" else "TEST"

# Rutas en Unidad G: (Google Drive para escritorio - entorno local Windows)
DIR_HISTORICO_PROG  <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Programaciones"
DIR_CONTEO_DRIVE_G  <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta"

# IDs públicos de Google Drive (para despliegue en shinyapps.io sin unidad G:)
# Pega aquí el ID público o enlace compartido de Google Drive de cada archivo
IDS_DRIVE_CONTEO <- list(
  test = list(
    bd_rds      = "1CgliSI4oKgR5KbS1dvyx0LgZmgX0U223", # ID de conteo_bd_test.rds en Google Drive
    bd_excel    = "1_rFAG0HJ9t-x4czcTy6bn1rVMpn8lrw6", # ID de Conteo_de_Fruta_test.xlsx en Google Drive
    errores_rds = "1tuD8K5_ZoVLIvEJE-Mb2tU6ZG3x5hoRc"  # ID de registro_errores_test.rds en Google Drive
  ),
  produccion = list(
    bd_rds      = "1aLzQce6JjkKEJfbTTWavOgdubDCoffMs", # ID de conteo_bd_produccion.rds en Google Drive
    bd_excel    = "173-yuVFnwshv-2QTCAZTGmVv3vB8nwIe", # ID de Conteo_de_Fruta_2026.xlsx en Google Drive
    errores_rds = "1WO0stCyPhasLP9CPTK70helXMTFiISao"  # ID de registro_errores_produccion.rds en Google Drive
  ),
  programaciones_rds = "1xSbTcJ_FMode4oRkS9nGxLNnhb1X2hTC" # ID de CONTEO_programaciones_consolidadas.rds en Proyectos R/estado_apps
)

# Autenticación OAuth2 Corporativa (Google Identity Services - solo @acpagro.com)
GOOGLE_OAUTH_CLIENT_ID   <- "595456790689-2c6t1d73cqb5sbmb7r9sbc4l78k861pj.apps.googleusercontent.com"
GOOGLE_DOMINIO_PERMITIDO <- "acpagro.com"

# URLs públicas de OneDrive (Programaciones semana actual - funciona en Windows y shinyapps.io Linux)
ONEDRIVE_PROG_SHARE_URL    <- "https://1drv.ms/x/c/4f15292e096846ac/IQDAEAynv_YnQKz_lzkK1kqMAfF9K8lv15zZIiGvWQ4KkqY?e=E67uFw"
ONEDRIVE_PROG_DOWNLOAD_URL <- "https://onedrive.live.com/personal/4f15292e096846ac/_layouts/15/download.aspx?UniqueId=a70c10c0-f6bf-4027-acff-97390ad64a8c"

# Rutas relativas portables (compatibles con local y shinyapps.io)
resolver_ruta_local <- function(nombre_archivo) {
  if (file.exists(nombre_archivo)) return(nombre_archivo)
  ruta_conteo <- file.path("d:/ACP/conteo", nombre_archivo)
  if (dir.exists("d:/ACP/conteo") && !grepl("^/", getwd())) {
    if (normalizePath(getwd(), winslash = "/", mustWork = FALSE) == "d:/ACP/conteo") {
      return(nombre_archivo)
    }
  }
  nombre_archivo
}

RUTA_ONEDRIVE_LOCAL <- resolver_ruta_local("PROGRAMACIONES_SEMANA_ACTUAL.xlsx")
RUTA_CACHE_RDS      <- resolver_ruta_local("programaciones_consolidadas.rds")
SCRIPT_DOWNLOAD_PS1 <- resolver_ruta_local("download_onedrive.ps1")

# Rutas activas de Base de Datos de Conteo según ENTORNO_CONTEO
NOMBRE_EXCEL_ACTIVO         <- if (ES_ENTORNO_PROD) "Conteo_de_Fruta_2026.xlsx" else "Conteo_de_Fruta_test.xlsx"
NOMBRE_RDS_ACTIVO           <- if (ES_ENTORNO_PROD) "conteo_bd_produccion.rds"  else "conteo_bd_test.rds"

RUTA_CONTEO_HISTORICO_EXCEL <- file.path(DIR_CONTEO_DRIVE_G, "Conteo_de_Fruta_2026.xlsx")
RUTA_CONTEO_TEST_EXCEL      <- file.path(DIR_CONTEO_DRIVE_G, "Conteo_de_Fruta_test.xlsx")
RUTA_CONTEO_EXCEL_ACTIVO    <- file.path(DIR_CONTEO_DRIVE_G, NOMBRE_EXCEL_ACTIVO)

RUTA_CONTEO_RDS_LOCAL       <- resolver_ruta_local(NOMBRE_RDS_ACTIVO)
RUTA_CONTEO_RDS_DRIVE_G     <- file.path(DIR_CONTEO_DRIVE_G, NOMBRE_RDS_ACTIVO)
RUTA_CONTEO_CACHE_RDS       <- RUTA_CONTEO_RDS_LOCAL

NOMBRE_RDS_ERRORES_ACTIVO   <- if (ES_ENTORNO_PROD) "registro_errores_produccion.rds" else "registro_errores_test.rds"
RUTA_ERRORES_RDS_LOCAL      <- resolver_ruta_local(NOMBRE_RDS_ERRORES_ACTIVO)
RUTA_ERRORES_RDS_DRIVE_G    <- file.path(DIR_CONTEO_DRIVE_G, NOMBRE_RDS_ERRORES_ACTIVO)

ID_DRIVE_RDS_ACTIVO         <- if (ES_ENTORNO_PROD) IDS_DRIVE_CONTEO$produccion$bd_rds      else IDS_DRIVE_CONTEO$test$bd_rds
ID_DRIVE_EXCEL_ACTIVO       <- if (ES_ENTORNO_PROD) IDS_DRIVE_CONTEO$produccion$bd_excel    else IDS_DRIVE_CONTEO$test$bd_excel
ID_DRIVE_ERRORES_ACTIVO     <- if (ES_ENTORNO_PROD) IDS_DRIVE_CONTEO$produccion$errores_rds else IDS_DRIVE_CONTEO$test$errores_rds

# Helper universal de descarga desde Google Drive mediante ID público (compatible con shinyapps.io)
descargar_archivo_drive_publico <- function(id_archivo, destino, min_bytes = 5000) {
  if (is.null(id_archivo) || !nzchar(trimws(id_archivo))) return(FALSE)
  id_limpio <- trimws(id_archivo)
  id_limpio <- sub(".*[?&]id=([^&]+).*", "\\1", id_limpio)
  id_limpio <- sub(".*/d/([^/]+).*", "\\1", id_limpio)
  url_drive <- sprintf(
    "https://drive.usercontent.google.com/download?id=%s&export=download&confirm=t&nocache=%d",
    id_limpio, as.integer(Sys.time())
  )
  
  tmp_dl <- tempfile(fileext = ".tmp")
  on.exit(unlink(tmp_dl), add = TRUE)
  
  es_valido <- function(path) {
    if (!file.exists(path) || file.size(path) < min_bytes) return(FALSE)
    # Verificar que Google Drive no haya devuelto una página HTML de error/permisos
    primeros_bytes <- tryCatch(readBin(path, what = "raw", n = 64), error = function(e) raw(0))
    txt_head <- suppressWarnings(rawToChar(primeros_bytes[primeros_bytes > 0]))
    if (grepl("<!DOCTYPE|<html", txt_head, ignore.case = TRUE, useBytes = TRUE)) return(FALSE)
    TRUE
  }
  
  # Intento 1: httr::GET
  ok_httr <- tryCatch({
    res <- httr::GET(
      url_drive,
      httr::write_disk(tmp_dl, overwrite = TRUE),
      httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36"),
      httr::timeout(120)
    )
    httr::status_code(res) == 200 && es_valido(tmp_dl)
  }, error = function(e) FALSE)
  
  if (isTRUE(ok_httr)) {
    file.copy(tmp_dl, destino, overwrite = TRUE)
    message(sprintf("[GOOGLE DRIVE] Descargado %s (%.2f MB)", basename(destino), file.size(destino) / (1024 * 1024)))
    return(TRUE)
  }
  
  # Intento 2: download.file fallback
  ok_dl <- tryCatch({
    metodo <- if (capabilities("libcurl")) "libcurl" else "auto"
    download.file(url_drive, destfile = tmp_dl, mode = "wb", method = metodo, quiet = TRUE)
    es_valido(tmp_dl)
  }, error = function(e) FALSE)
  
  if (isTRUE(ok_dl)) {
    file.copy(tmp_dl, destino, overwrite = TRUE)
    message(sprintf("[GOOGLE DRIVE] Descargado vía fallback %s (%.2f MB)", basename(destino), file.size(destino) / (1024 * 1024)))
    return(TRUE)
  }
  
  FALSE
}

# Validar access_token de Google OAuth2 en el servidor y exigir dominio corporativo (@acpagro.com)
validar_token_google_usuario <- function(access_token, dominio_permitido = GOOGLE_DOMINIO_PERMITIDO) {
  if (is.null(access_token) || !is.character(access_token) || !nzchar(trimws(access_token))) {
    return(list(valid = FALSE, reason = "Token de acceso vacío o ausente."))
  }
  
  res <- tryCatch({
    httr::GET(
      "https://www.googleapis.com/oauth2/v3/userinfo",
      httr::add_headers(Authorization = paste("Bearer", trimws(access_token))),
      httr::timeout(20)
    )
  }, error = function(e) NULL)
  
  if (is.null(res) || httr::status_code(res) != 200) {
    return(list(valid = FALSE, reason = "La sesión de Google expiró o no es válida. Vuelve a iniciar sesión."))
  }
  
  info <- tryCatch(httr::content(res, as = "parsed", type = "application/json"), error = function(e) NULL)
  if (is.null(info) || is.null(info$email) || !nzchar(info$email)) {
    return(list(valid = FALSE, reason = "No se pudo verificar el correo de Google."))
  }
  
  email_norm <- tolower(trimws(as.character(info$email)))
  dom_email  <- sub("^.*@", "", email_norm)
  hd_norm    <- if (!is.null(info$hd)) tolower(trimws(as.character(info$hd))) else ""
  dom_req    <- tolower(trimws(dominio_permitido))
  
  if (nzchar(dom_req) && !(identical(dom_email, dom_req) || identical(hd_norm, dom_req))) {
    return(list(
      valid  = FALSE,
      email  = email_norm,
      reason = sprintf("Acceso denegado para %s. Solo se permiten cuentas corporativas @%s.", email_norm, dom_req)
    ))
  }
  
  list(
    valid        = TRUE,
    email        = email_norm,
    name         = if (!is.null(info$name) && nzchar(info$name)) as.character(info$name) else email_norm,
    picture      = if (!is.null(info$picture)) as.character(info$picture) else "",
    hd           = hd_norm,
    access_token = trimws(access_token)
  )
}

# Descarga autenticada desde Google Drive REST API v3 (Unidades Compartidas incluidas)
descargar_archivo_drive_autenticado <- function(id_archivo, destino, access_token = NULL, min_bytes = 5000) {
  if (is.null(id_archivo) || !nzchar(trimws(id_archivo))) return(FALSE)
  id_limpio <- trimws(id_archivo)
  id_limpio <- sub(".*[?&]id=([^&]+).*", "\\1", id_limpio)
  id_limpio <- sub(".*/d/([^/]+).*", "\\1", id_limpio)
  
  if (!is.null(access_token) && nzchar(trimws(access_token))) {
    url_api <- sprintf("https://www.googleapis.com/drive/v3/files/%s?alt=media&supportsAllDrives=true", id_limpio)
    tmp_dl  <- tempfile(fileext = ".tmp")
    on.exit(unlink(tmp_dl), add = TRUE)
    
    ok_api <- tryCatch({
      res <- httr::GET(
        url_api,
        httr::add_headers(Authorization = paste("Bearer", trimws(access_token))),
        httr::write_disk(tmp_dl, overwrite = TRUE),
        httr::timeout(180)
      )
      httr::status_code(res) == 200 && file.exists(tmp_dl) && file.size(tmp_dl) >= min_bytes
    }, error = function(e) FALSE)
    
    if (isTRUE(ok_api)) {
      file.copy(tmp_dl, destino, overwrite = TRUE)
      message(sprintf("[DRIVE API] Descargado autenticado %s (%.2f MB)", basename(destino), file.size(destino) / (1024 * 1024)))
      return(TRUE)
    }
  }
  
  # Fallback a descarga por enlace público
  descargar_archivo_drive_publico(id_limpio, destino, min_bytes = min_bytes)
}

# Subida/sobrescritura autenticada en Google Drive REST API v3 (Resumable Upload para archivos grandes .xlsx/.rds)
subir_archivo_drive_autenticado <- function(id_archivo, ruta_local, access_token,
                                            mime_type = "application/octet-stream") {
  if (is.null(id_archivo) || !nzchar(trimws(id_archivo))) {
    return(list(success = FALSE, message = "ID de archivo en Google Drive no configurado."))
  }
  if (is.null(ruta_local) || !file.exists(ruta_local)) {
    return(list(success = FALSE, message = paste("Archivo local no encontrado para subir:", ruta_local)))
  }
  if (is.null(access_token) || !nzchar(trimws(access_token))) {
    return(list(success = FALSE, code = 401L, message = "Sesión de Google no iniciada. Conecta tu correo @acpagro.com para guardar en Drive."))
  }
  
  id_limpio <- trimws(id_archivo)
  id_limpio <- sub(".*[?&]id=([^&]+).*", "\\1", id_limpio)
  id_limpio <- sub(".*/d/([^/]+).*", "\\1", id_limpio)
  tok       <- trimws(access_token)
  fsize     <- file.size(ruta_local)
  
  # Paso 1: Iniciar sesión Resumable Upload (soporta archivos de cualquier tamaño y Unidades Compartidas)
  url_init <- sprintf(
    "https://www.googleapis.com/upload/drive/v3/files/%s?uploadType=resumable&supportsAllDrives=true",
    id_limpio
  )
  
  res_init <- tryCatch({
    httr::PATCH(
      url_init,
      httr::add_headers(
        Authorization           = paste("Bearer", tok),
        `Content-Type`          = "application/json; charset=UTF-8",
        `X-Upload-Content-Type` = mime_type,
        `X-Upload-Content-Length` = as.character(fsize)
      ),
      body = "{}",
      httr::timeout(45)
    )
  }, error = function(e) {
    return(list(.error = as.character(e$message)))
  })
  
  if (is.list(res_init) && !is.null(res_init$.error)) {
    return(list(success = FALSE, message = paste("Error de red al conectar con Google Drive:", res_init$.error)))
  }
  
  st_init <- httr::status_code(res_init)
  if (st_init == 401L) {
    return(list(success = FALSE, code = 401L, message = "Tu sesión de Google expiró (1 h). Haz clic en 'Renovar sesión Google' y vuelve a guardar."))
  }
  if (st_init == 403L) {
    return(list(success = FALSE, code = 403L, message = "Tu correo @acpagro.com no tiene permiso de Editor sobre este archivo en Google Drive."))
  }
  if (st_init < 200L || st_init >= 300L) {
    err_txt <- tryCatch(httr::content(res_init, as = "text", encoding = "UTF-8"), error = function(e) "")
    return(list(success = FALSE, code = st_init, message = sprintf("Error HTTP %d al iniciar subida a Drive: %s", st_init, substr(err_txt, 1, 200))))
  }
  
  upload_uri <- httr::headers(res_init)[["location"]]
  if (is.null(upload_uri) || !nzchar(upload_uri)) {
    return(list(success = FALSE, message = "Google Drive no devolvió URL de subida resumable."))
  }
  
  # Paso 2: Enviar binario completo
  res_put <- tryCatch({
    httr::PUT(
      upload_uri,
      httr::add_headers(
        Authorization  = paste("Bearer", tok),
        `Content-Type` = mime_type
      ),
      body = httr::upload_file(ruta_local, type = mime_type),
      httr::timeout(300)
    )
  }, error = function(e) {
    return(list(.error = as.character(e$message)))
  })
  
  if (is.list(res_put) && !is.null(res_put$.error)) {
    return(list(success = FALSE, message = paste("Error de red al subir archivo a Drive:", res_put$.error)))
  }
  
  st_put <- httr::status_code(res_put)
  if (st_put >= 200L && st_put < 300L) {
    message(sprintf("[DRIVE API] Subido exitosamente %s (%.2f MB) -> ID %s", basename(ruta_local), fsize / (1024 * 1024), id_limpio))
    return(list(success = TRUE, code = st_put, size_mb = round(fsize / (1024 * 1024), 2)))
  }
  
  err_put <- tryCatch(httr::content(res_put, as = "text", encoding = "UTF-8"), error = function(e) "")
  list(success = FALSE, code = st_put, message = sprintf("Error HTTP %d al escribir en Drive: %s", st_put, substr(err_put, 1, 200)))
}

# Normalización de módulos ACP (preserva siempre submódulos 9.1/9.2, 11.1/11.2, 13.1/13.2 y 14.1/14.2)
normalizar_modulo_acp <- function(modulo, turno, es_camp_2026 = TRUE) {
  mod_chr   <- sub("\\.0+$", "", trimws(as.character(modulo)))
  turno_num <- suppressWarnings(as.numeric(turno))
  
  case_when(
    mod_chr == "13" & between(turno_num, 1, 9)               ~ "13.1",
    mod_chr == "13" & turno_num >= 10                        ~ "13.2",
    mod_chr == "14" & between(turno_num, 1, 8)               ~ "14.1",
    mod_chr == "14" & turno_num >= 9                         ~ "14.2",
    mod_chr == "9"  & between(turno_num, 1, 11)              ~ "9.2",
    mod_chr == "9"  & turno_num >= 12                        ~ "9.1",
    mod_chr == "11" & between(turno_num, 1, 12)              ~ "11.1",
    mod_chr == "11" & turno_num >= 13                        ~ "11.2",
    TRUE                                                     ~ mod_chr
  )
}

# Limpieza robusta de nombre de módulo
limpiar_modulo_texto <- function(mod_raw) {
  s <- trimws(as.character(mod_raw))
  if (length(s) == 0) return(character(0))
  es_total <- grepl("^total", s, ignore.case = TRUE)
  num <- suppressWarnings(as.numeric(s))
  out <- s
  es_num <- !is.na(num) & !es_total
  if (any(es_num)) {
    num_sub <- num[es_num]
    num_red <- round(num_sub, 1)
    es_int <- abs(num_red - round(num_sub)) < 1e-5
    str_clean <- if_else(es_int, as.character(as.integer(round(num_sub))), sprintf("%.1f", num_red))
    out[es_num] <- str_clean
  }
  out[es_total] <- NA_character_
  out
}

# Clasificador de color a día
clasificar_color_dia <- function(fill_hex, fecha_lunes) {
  if (is.null(fill_hex) || is.na(fill_hex)) return(list(dia = "Viernes", fecha = fecha_lunes + days(4), color = "#94A3B8"))
  hex <- toupper(trimws(as.character(fill_hex)))
  if (nchar(hex) == 8) hex <- substr(hex, 3, 8)
  r <- strtoi(substr(hex, 1, 2), 16)
  g <- strtoi(substr(hex, 3, 4), 16)
  b <- strtoi(substr(hex, 5, 6), 16)
  if (is.na(r) || is.na(g) || is.na(b)) return(list(dia = "Viernes", fecha = fecha_lunes + days(4), color = "#94A3B8"))
  if (r > 240 && g > 240 && b > 240) return(list(dia = "Viernes", fecha = fecha_lunes + days(4), color = "#94A3B8"))
  if (g > r && g > b) return(list(dia = "Lunes", fecha = fecha_lunes, color = "#34A853"))
  if (r > 200 && g > 150 && b < 100) return(list(dia = "Martes", fecha = fecha_lunes + days(1), color = "#FBBC04"))
  if (r > 180 && g < 100 && b < 100) return(list(dia = "Miércoles", fecha = fecha_lunes + days(2), color = "#EA4335"))
  if (b > r && b > 180) return(list(dia = "Jueves", fecha = fecha_lunes + days(3), color = "#4285F4"))
  return(list(dia = "Lunes", fecha = fecha_lunes, color = "#34A853"))
}

# Extracción de catálogo maestro de DNIs, nombres y asignación de equipo
obtener_master_dni <- function() {
  archivos_candidatos <- c(
    RUTA_ONEDRIVE_LOCAL,
    file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 46.xlsx"),
    file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 45.xlsx"),
    file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 44.xlsx")
  )
  dni_lista <- list()
  for (f in archivos_candidatos) {
    if (file.exists(f)) {
      tryCatch({
        shs <- readxl::excel_sheets(f)
        if ("DNI" %in% shs) {
          df_raw <- suppressMessages(readxl::read_excel(f, sheet = "DNI"))
          if (ncol(df_raw) >= 2) {
            nms_lower <- tolower(names(df_raw))
            col_d  <- which(grepl("^dni", nms_lower))[1]
            if (is.na(col_d)) col_d <- 1
            col_n  <- which(grepl("evalua|nombre|personal|trabajador", nms_lower))[1]
            if (is.na(col_n)) col_n <- 2
            col_eq <- which(grepl("^equipo", nms_lower))[1]
            col_cg <- which(grepl("cargo", nms_lower))[1]
            col_md <- which(grepl("m[oó]dulo", nms_lower))[1]
            
            d_vals <- trimws(as.character(as.integer(suppressWarnings(as.numeric(df_raw[[col_d]])))))
            d_orig <- trimws(as.character(df_raw[[col_d]]))
            d_clean <- dplyr::if_else(!is.na(d_vals) & nzchar(d_vals), d_vals, d_orig)
            
            n_vals <- trimws(as.character(df_raw[[col_n]]))
            
            eq_vals <- if (!is.na(col_eq)) trimws(as.character(df_raw[[col_eq]])) else "No"
            tiene_eq <- grepl("^s[ií]", tolower(eq_vals))
            
            cargo_vals <- if (!is.na(col_cg)) trimws(as.character(df_raw[[col_cg]])) else "Evaluador"
            mod_vals   <- if (!is.na(col_md)) trimws(as.character(df_raw[[col_md]])) else ""
            
            df_clean <- tibble(
              DNI = d_clean,
              Nombre_Completo = n_vals,
              Cargo = cargo_vals,
              Modulo_Asignado = mod_vals,
              Equipo = dplyr::if_else(tiene_eq, "Si", "No"),
              Tiene_Equipo = tiene_eq
            ) %>%
              filter(!is.na(DNI) & nzchar(DNI) & !is.na(Nombre_Completo) & nzchar(Nombre_Completo))
            
            dni_lista[[length(dni_lista) + 1]] <- df_clean
          }
        }
      }, error = function(e) NULL)
    }
  }
  if (length(dni_lista) > 0) {
    bind_rows(dni_lista) %>% distinct(DNI, .keep_all = TRUE)
  } else {
    tibble(
      DNI = character(0),
      Nombre_Completo = character(0),
      Cargo = character(0),
      Modulo_Asignado = character(0),
      Equipo = character(0),
      Tiene_Equipo = logical(0)
    )
  }
}

# Semana ISO en curso en horario de Lima (el archivo de OneDrive SIEMPRE corresponde a la semana en curso)
obtener_semana_en_curso_lima <- function() {
  as.integer(lubridate::isoweek(lubridate::now(tzone = "America/Lima")))
}

# Calcular el lunes calendario exacto de una semana ISO (Lunes = día 1 .. Sábado = día 6)
calcular_lunes_semana_iso <- function(sem_num, anio = NULL) {
  hoy_lima <- as.Date(lubridate::now(tzone = "America/Lima"))
  anio_ref <- if (is.null(anio) || is.na(anio)) lubridate::isoyear(hoy_lima) else as.integer(anio)
  jan4 <- as.Date(sprintf("%04d-01-04", anio_ref))
  lunes_sem1 <- jan4 - (lubridate::wday(jan4, week_start = 1) - 1L)
  lunes_sem1 + (max(1L, as.integer(sem_num)) - 1L) * 7L
}

# El archivo de OneDrive siempre corresponde a la semana ISO en curso (ignora textos/fechas tipeadas en el Excel)
detectar_semana_archivo_onedrive <- function(path = RUTA_ONEDRIVE_LOCAL) {
  obtener_semana_en_curso_lima()
}

# Obtener la semana actual vigente: siempre la semana ISO en curso en Lima
obtener_semana_actual_onedrive <- function(df_prog = NULL) {
  obtener_semana_en_curso_lima()
}

# Helpers para leer filas ocultas y muestras programadas (ej. "1 de 6 PL", "2 de 8 PL") en Excel de Programación
obtener_filas_ocultas_xlsx <- function(path) {
  out <- list()
  if (is.null(path) || !file.exists(path)) return(out)
  tmp_dir <- tempfile("xlsx_hid_")
  dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  tryCatch({
    utils::unzip(path, exdir = tmp_dir)
    wb_path   <- file.path(tmp_dir, "xl", "workbook.xml")
    rels_path <- file.path(tmp_dir, "xl", "_rels", "workbook.xml.rels")
    if (!file.exists(wb_path) || !file.exists(rels_path)) return(out)
    wb_txt   <- paste(readLines(wb_path, warn = FALSE, encoding = "UTF-8"), collapse = "")
    rels_txt <- paste(readLines(rels_path, warn = FALSE, encoding = "UTF-8"), collapse = "")
    
    # Mapear r:id -> Target
    rel_tags <- regmatches(rels_txt, gregexpr("<Relationship[^>]+>", rels_txt))[[1]]
    rid_map <- character(0)
    for (rt in rel_tags) {
      id_m  <- regmatches(rt, regexpr('Id="[^"]+"', rt))
      tgt_m <- regmatches(rt, regexpr('Target="[^"]+"', rt))
      if (length(id_m) == 1 && length(tgt_m) == 1) {
        id_v  <- sub('^Id="([^"]+)"$', "\\1", id_m)
        tgt_v <- sub('^Target="([^"]+)"$', "\\1", tgt_m)
        rid_map[id_v] <- tgt_v
      }
    }
    
    # Mapear sheet name -> archivo XML
    sh_tags <- regmatches(wb_txt, gregexpr("<sheet [^>]+>", wb_txt))[[1]]
    for (st in sh_tags) {
      nm_m  <- regmatches(st, regexpr('name="[^"]+"', st))
      rid_m <- regmatches(st, regexpr('r:id="[^"]+"', st))
      if (length(nm_m) == 1 && length(rid_m) == 1) {
        sh_name <- sub('^name="([^"]+)"$', "\\1", nm_m)
        sh_name <- gsub("&amp;", "&", sh_name, fixed = TRUE)
        rid_v   <- sub('^r:id="([^"]+)"$', "\\1", rid_m)
        tgt     <- unname(rid_map[rid_v])
        if (!is.na(tgt) && nzchar(tgt)) {
          tgt_clean <- sub("^/?xl/", "", tgt)
          sh_xml <- file.path(tmp_dir, "xl", tgt_clean)
          if (file.exists(sh_xml)) {
            xml_txt <- paste(readLines(sh_xml, warn = FALSE, encoding = "UTF-8"), collapse = "")
            hid_tags <- regmatches(xml_txt, gregexpr('<row[^>]*hidden="(1|true)"[^>]*>', xml_txt))[[1]]
            if (length(hid_tags) > 0) {
              r_nums <- suppressWarnings(as.integer(sub('.*r="([0-9]+)".*', "\\1", hid_tags)))
              r_nums <- unique(r_nums[!is.na(r_nums)])
              if (length(r_nums) > 0) out[[sh_name]] <- r_nums
            }
          }
        }
      }
    }
  }, error = function(e) NULL)
  out
}

parsear_muestra_programacion <- function(txt_vec) {
  n <- length(txt_vec)
  if (n == 0) {
    return(list(
      puntos = integer(0),
      muestras = integer(0),
      texto = character(0)
    ))
  }
  txt_clean <- trimws(ifelse(is.na(txt_vec), "", as.character(txt_vec)))
  pts <- rep(2L, n)
  mues <- rep(NA_integer_, n)
  txt_out <- rep(NA_character_, n)
  
  ok <- grepl("^([1-9])\\s*de\\s*([0-9]+)", txt_clean, ignore.case = TRUE)
  if (any(ok)) {
    sub_ok <- txt_clean[ok]
    p_v <- suppressWarnings(as.integer(sub("^([1-9])\\s*de\\s*([0-9]+).*$", "\\1", sub_ok, ignore.case = TRUE)))
    m_v <- suppressWarnings(as.integer(sub("^([1-9])\\s*de\\s*([0-9]+).*$", "\\2", sub_ok, ignore.case = TRUE)))
    pts[ok]     <- ifelse(!is.na(p_v) & p_v >= 1L, p_v, 2L)
    mues[ok]    <- m_v
    txt_out[ok] <- sub_ok
  }
  list(puntos = pts, muestras = mues, texto = txt_out)
}

# Parser avanzado con extracción de día por color (tidyxl)
parse_archivo_programacion_con_colores <- function(path, semana_override = NULL, master_dni = NULL) {
  if (!file.exists(path)) return(NULL)
  
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) character(0))
  if (length(sheets) == 0) return(NULL)
  
  # DNI local si existe
  df_dni_local <- tibble(
    DNI = character(0),
    Nombre_Completo = character(0),
    Cargo = character(0),
    Modulo_Asignado = character(0),
    Equipo = character(0),
    Tiene_Equipo = logical(0)
  )
  if ("DNI" %in% sheets) {
    tryCatch({
      dni_raw <- suppressMessages(readxl::read_excel(path, sheet = "DNI"))
      if (ncol(dni_raw) >= 2) {
        nms_lower <- tolower(names(dni_raw))
        col_d  <- which(grepl("^dni", nms_lower))[1]
        if (is.na(col_d)) col_d <- 1
        col_n  <- which(grepl("evalua|nombre|personal|trabajador", nms_lower))[1]
        if (is.na(col_n)) col_n <- 2
        col_eq <- which(grepl("^equipo", nms_lower))[1]
        col_cg <- which(grepl("cargo", nms_lower))[1]
        col_md <- which(grepl("m[oó]dulo", nms_lower))[1]
        
        d_vals <- trimws(as.character(as.integer(suppressWarnings(as.numeric(dni_raw[[col_d]])))))
        d_orig <- trimws(as.character(dni_raw[[col_d]]))
        d_clean <- dplyr::if_else(!is.na(d_vals) & nzchar(d_vals), d_vals, d_orig)
        
        n_vals <- trimws(as.character(dni_raw[[col_n]]))
        eq_vals <- if (!is.na(col_eq)) trimws(as.character(dni_raw[[col_eq]])) else "No"
        tiene_eq <- grepl("^s[ií]", tolower(eq_vals))
        
        cargo_vals <- if (!is.na(col_cg)) trimws(as.character(dni_raw[[col_cg]])) else "Evaluador"
        mod_vals   <- if (!is.na(col_md)) trimws(as.character(dni_raw[[col_md]])) else ""
        
        df_dni_local <- tibble(
          DNI = d_clean,
          Nombre_Completo = n_vals,
          Cargo = cargo_vals,
          Modulo_Asignado = mod_vals,
          Equipo = dplyr::if_else(tiene_eq, "Si", "No"),
          Tiene_Equipo = tiene_eq
        ) %>%
          filter(!is.na(DNI) & nzchar(DNI) & !is.na(Nombre_Completo) & nzchar(Nombre_Completo)) %>%
          distinct(DNI, .keep_all = TRUE)
      }
    }, error = function(e) NULL)
  }
  
  dni_lookup <- if (!is.null(master_dni) && nrow(master_dni) > 0) {
    bind_rows(df_dni_local, master_dni) %>% distinct(DNI, .keep_all = TRUE)
  } else {
    df_dni_local
  }
  
  sem_val <- semana_override
  if (is.null(sem_val) || is.na(sem_val)) {
    sem_from_file <- gsub("[^0-9]", "", basename(path))
    if (nzchar(sem_from_file)) {
      sem_val <- as.integer(sem_from_file)
    } else {
      sem_val <- detectar_semana_archivo_onedrive(path)
    }
  }
  
  mod_sheets <- sheets[grepl("^MOD|TEST", sheets, ignore.case = TRUE)]
  formats <- tryCatch(xlsx_formats(path), error = function(e) NULL)
  filas_ocultas_map <- obtener_filas_ocultas_xlsx(path)
  registros_lista <- list()
  
  for (sh in mod_sheets) {
    tryCatch({
      cells <- xlsx_cells(path, sheets = sh)
      if (nrow(cells) == 0) next
      filas_ocultas_sh <- if (!is.null(filas_ocultas_map[[sh]])) filas_ocultas_map[[sh]] else integer(0)
      
      if (!is.null(formats)) {
        cells <- cells %>% mutate(fill_rgb = formats$local$fill$patternFill$fgColor$rgb[local_format_id])
      } else {
        cells$fill_rgb <- NA_character_
      }
      
      # Fecha de inicio de la semana: SIEMPRE el lunes calendario de la semana ISO (ignorando fechas tipeadas en el Excel)
      fecha_lunes <- calcular_lunes_semana_iso(sem_val)

      # Extraer leyenda de días (colores) y asignar fechas exactas Lunes..Sábado desde fecha_lunes
      cells_legend <- cells %>% filter(row %in% 3:12, col %in% 1:4)
      dias_match <- cells_legend %>%
        filter(grepl("^(lunes|martes|mi[eé]rcoles|jueves|viernes|s[aá]bado)", tolower(character))) %>%
        select(row, col, dia = character, fill_rgb)

      leyenda <- dias_match %>%
        mutate(
          dia_norm = case_when(
            grepl("lunes", tolower(dia)) ~ "Lunes",
            grepl("martes", tolower(dia)) ~ "Martes",
            grepl("mi[eé]rcoles", tolower(dia)) ~ "Miércoles",
            grepl("jueves", tolower(dia)) ~ "Jueves",
            grepl("viernes", tolower(dia)) ~ "Viernes",
            grepl("s[aá]bado", tolower(dia)) ~ "Sábado",
            TRUE ~ dia
          ),
          offset_dia = case_when(
            dia_norm == "Lunes"     ~ 0L,
            dia_norm == "Martes"    ~ 1L,
            dia_norm == "Miércoles" ~ 2L,
            dia_norm == "Jueves"    ~ 3L,
            dia_norm == "Viernes"   ~ 4L,
            dia_norm == "Sábado"    ~ 5L,
            TRUE ~ NA_integer_
          ),
          fecha_d = if_else(!is.na(offset_dia), fecha_lunes + offset_dia, as.Date(NA))
        ) %>%
        select(dia = dia_norm, fill_rgb, fecha = fecha_d) %>%
        filter(!is.na(dia))
      
      lider_cells <- cells %>% filter(row <= 3, grepl("LIDER\\s*:", character, ignore.case = TRUE))
      lider_modulo <- if (nrow(lider_cells) > 0) trimws(sub("^.*?LIDER\\s*:\\s*", "", lider_cells$character[1], ignore.case = TRUE)) else "No especificado"
      
      header_row_candidate <- cells %>% filter(row %in% 2:5, grepl("^modulo|^mod", tolower(character))) %>% pull(row)
      header_row <- if (length(header_row_candidate) > 0) header_row_candidate[1] else 3
      
      headers <- cells %>% filter(row == header_row) %>% select(col, character)
      col_mod   <- headers %>% filter(grepl("^m[oó]dulo|^mod$", tolower(character))) %>% pull(col)
      col_tur   <- headers %>% filter(grepl("^turno|^tur$", tolower(character))) %>% pull(col)
      col_valv  <- headers %>% filter(grepl("^v[aá]lvula|^valv$", tolower(character))) %>% pull(col)
      col_var   <- headers %>% filter(grepl("^variedad|^var$", tolower(character))) %>% pull(col)
      
      col_flores   <- headers %>% filter(grepl("conteo.*flor", tolower(character))) %>% pull(col)
      col_fases    <- headers %>% filter(grepl("conteo.*fase", tolower(character))) %>% pull(col)
      col_florac   <- headers %>% filter(grepl("^floraci[oó]n", tolower(character))) %>% pull(col)
      col_pesos    <- headers %>% filter(grepl("^peso", tolower(character))) %>% pull(col)
      col_inducc   <- headers %>% filter(grepl("inducci[oó]n", tolower(character))) %>% pull(col)
      col_m_flores <- headers %>% filter(grepl("^m\\.?\\s*flor", tolower(character))) %>% pull(col)
      col_m_fases  <- headers %>% filter(grepl("^m\\.?\\s*fase", tolower(character))) %>% pull(col)
      
      if (length(col_valv) == 0) next
      
      data_cells <- cells %>% filter(row > header_row)
      if (length(filas_ocultas_sh) > 0) {
        data_cells <- data_cells %>% filter(!(row %in% filas_ocultas_sh))
      }
      valv_rows <- data_cells %>% filter(col == col_valv[1], !is.na(numeric) & numeric > 0) %>% select(row, valvula = numeric)
      if (nrow(valv_rows) == 0) next
      
      mods_by_row <- data_cells %>% filter(row %in% valv_rows$row, col == col_mod[1]) %>% select(row, mod_raw = character, mod_num = numeric) %>%
        mutate(modulo = coalesce(mod_raw, as.character(as.integer(mod_num))))
      turns_by_row <- data_cells %>% filter(row %in% valv_rows$row, col == col_tur[1]) %>% select(row, turno = numeric)
      vars_by_row  <- data_cells %>% filter(row %in% valv_rows$row, col == col_var[1]) %>% select(row, variedad = character)
      
      mf_by_row <- if (length(col_m_flores) > 0) {
        data_cells %>% filter(row %in% valv_rows$row, col == col_m_flores[1]) %>% select(row, m_flores_txt = character)
      } else {
        tibble(row = integer(0), m_flores_txt = character(0))
      }
      mfa_by_row <- if (length(col_m_fases) > 0) {
        data_cells %>% filter(row %in% valv_rows$row, col == col_m_fases[1]) %>% select(row, m_fases_txt = character)
      } else {
        tibble(row = integer(0), m_fases_txt = character(0))
      }
      
      base_rows <- valv_rows %>%
        left_join(mods_by_row, by = "row") %>%
        left_join(turns_by_row, by = "row") %>%
        left_join(vars_by_row, by = "row") %>%
        left_join(mf_by_row, by = "row") %>%
        left_join(mfa_by_row, by = "row") %>%
        mutate(
          modulo_clean = limpiar_modulo_texto(modulo),
          modulo_norm  = normalizar_modulo_acp(modulo_clean, turno, es_camp_2026 = TRUE)
        ) %>%
        filter(!is.na(modulo_clean))
      
      lab_cols <- list()
      if (length(col_flores) > 0) lab_cols[["Conteo de Flores"]] <- col_flores[1]
      if (length(col_fases) > 0)  lab_cols[["Conteo de Fases"]]  <- col_fases[1]
      if (length(col_florac) > 0) lab_cols[["Floración"]]        <- col_florac[1]
      if (length(col_pesos) > 0)  lab_cols[["Pesos"]]            <- col_pesos[1]
      if (length(col_inducc) > 0) lab_cols[["Inducción Floral"]] <- col_inducc[1]
      
      for (lab_name in names(lab_cols)) {
        c_idx <- lab_cols[[lab_name]]
        cells_lab <- data_cells %>%
          filter(row %in% base_rows$row, col == c_idx) %>%
          select(row, worker_num = numeric, worker_chr = character, fill_rgb) %>%
          mutate(dni_val = trimws(coalesce(as.character(as.integer(worker_num)), worker_chr, ""))) %>%
          filter(nzchar(dni_val) & !(dni_val %in% c("0", "-", "--", "N/A", "NA")))
        
        if (nrow(cells_lab) == 0) next
        
        cells_lab_dias <- cells_lab %>% left_join(leyenda, by = "fill_rgb")
        for (idx in which(is.na(cells_lab_dias$dia))) {
          c_res <- clasificar_color_dia(cells_lab_dias$fill_rgb[idx], fecha_lunes)
          cells_lab_dias$dia[idx] <- c_res$dia
          cells_lab_dias$fecha[idx] <- c_res$fecha
        }
        
        df_lab <- base_rows %>%
          inner_join(cells_lab_dias, by = "row")
        
        m_txt_raw <- if (identical(lab_name, "Conteo de Flores")) {
          df_lab$m_flores_txt
        } else if (identical(lab_name, "Conteo de Fases")) {
          df_lab$m_fases_txt
        } else {
          rep(NA_character_, nrow(df_lab))
        }
        m_parsed <- parsear_muestra_programacion(m_txt_raw)
        
        df_lab <- df_lab %>%
          mutate(
            Semana = paste0("Sem ", sem_val),
            Semana_Num = sem_val,
            Hoja = sh,
            Labor = lab_name,
            Puntos_Programados = m_parsed$puntos,
            Muestras_Programadas = m_parsed$muestras,
            Muestra_Programada = coalesce(m_parsed$texto, paste0(m_parsed$puntos, " pts")),
            Lider_Modulo = lider_modulo,
            Origen = if_else(grepl("SEMANA_ACTUAL", basename(path), ignore.case = TRUE), "OneDrive (Semana Actual)", "Red G: (Histórico)")
          ) %>%
          select(
            Semana,
            Semana_Num,
            Hoja,
            Modulo = modulo_norm,
            Turno = turno,
            Valvula = valvula,
            Variedad = variedad,
            Labor,
            Puntos_Programados,
            Muestras_Programadas,
            Muestra_Programada,
            DNI_o_Codigo = dni_val,
            Dia_Programado = dia,
            Fecha_Programada = fecha,
            Fill_RGB = fill_rgb,
            Lider_Modulo,
            Origen
          )
        registros_lista[[length(registros_lista) + 1]] <- df_lab
      }
    }, error = function(e) NULL)
  }
  
  if (length(registros_lista) == 0) return(NULL)
  
  df_prog <- bind_rows(registros_lista)
  if (nrow(dni_lookup) > 0) {
    df_prog <- df_prog %>%
      left_join(dni_lookup, by = c("DNI_o_Codigo" = "DNI")) %>%
      mutate(
        Trabajador = if_else(!is.na(Nombre_Completo) & nzchar(Nombre_Completo), Nombre_Completo, DNI_o_Codigo),
        Equipo = coalesce(Equipo, "No"),
        Tiene_Equipo = coalesce(Tiene_Equipo, FALSE)
      ) %>%
      select(-any_of(c("Nombre_Completo", "Modulo_Asignado")))
  } else {
    df_prog <- df_prog %>%
      mutate(
        Trabajador = DNI_o_Codigo,
        Equipo = "No",
        Tiene_Equipo = FALSE
      )
  }
  
  df_prog
}

descargar_desde_onedrive <- function() {
  # 1. Intento multiplataforma en R puro (funciona en shinyapps.io Linux y Windows)
  ok_httr <- tryCatch({
    h <- httr::handle(ONEDRIVE_PROG_SHARE_URL)
    httr::GET(
      ONEDRIVE_PROG_SHARE_URL,
      handle = h,
      httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36"),
      httr::timeout(45)
    )
    tmp_od <- tempfile(fileext = ".xlsx")
    on.exit(unlink(tmp_od), add = TRUE)
    res_dl <- httr::GET(
      ONEDRIVE_PROG_DOWNLOAD_URL,
      handle = h,
      httr::write_disk(tmp_od, overwrite = TRUE),
      httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36"),
      httr::timeout(60)
    )
    if (httr::status_code(res_dl) == 200 && file.exists(tmp_od) && file.size(tmp_od) > 50000) {
      file.copy(tmp_od, RUTA_ONEDRIVE_LOCAL, overwrite = TRUE)
      TRUE
    } else {
      FALSE
    }
  }, error = function(e) FALSE)
  if (isTRUE(ok_httr)) return(TRUE)
  
  # 2. Fallback Windows PowerShell
  if (.Platform$OS.type == "windows" && file.exists(SCRIPT_DOWNLOAD_PS1)) {
    cmd <- paste0("powershell -ExecutionPolicy Bypass -File \"", SCRIPT_DOWNLOAD_PS1, "\" -OutFile \"", normalizePath(RUTA_ONEDRIVE_LOCAL, mustWork = FALSE), "\"")
    res <- tryCatch(system(cmd, intern = TRUE), error = function(e) NULL)
    return(any(grepl("SUCCESS", res, ignore.case = TRUE)))
  }
  FALSE
}

# Sincronización incremental de programaciones históricas archivadas en Unidad G: (Red G:)
# Detecta archivos nuevos o modificados (por mtime/size) sin ralentizar el arranque cuando no hay cambios.
sincronizar_historico_red_g <- function(df_base, meta_base, sem_en_curso, forzar_reparse = FALSE, master_dni = NULL, semanas_forzar = integer(0)) {
  if (!dir.exists(DIR_HISTORICO_PROG)) {
    return(list(data = df_base, metadatos = meta_base, cambio = FALSE))
  }
  
  archivos <- list.files(DIR_HISTORICO_PROG, pattern = "\\.xlsx$", full.names = TRUE, ignore.case = TRUE)
  archivos <- archivos[!grepl("^~\\$", basename(archivos))]
  if (length(archivos) == 0) {
    return(list(data = df_base, metadatos = meta_base, cambio = FALSE))
  }
  
  extraer_sem_arch <- function(bn) {
    m <- regmatches(bn, regexec("SEM\\s*(\\d+)", bn, ignore.case = TRUE))[[1]]
    if (length(m) >= 2) suppressWarnings(as.integer(m[2])) else NA_integer_
  }
  
  sems_arch <- vapply(basename(archivos), extraer_sem_arch, integer(1))
  keep_idx <- which(!is.na(sems_arch) & sems_arch >= 44L & sems_arch != sem_en_curso)
  if (length(keep_idx) == 0) {
    return(list(data = df_base, metadatos = meta_base, cambio = FALSE))
  }
  
  archivos  <- archivos[keep_idx]
  sems_arch <- sems_arch[keep_idx]
  finfo     <- file.info(archivos)
  
  meta_valid <- !is.null(meta_base) && is.data.frame(meta_base) &&
    all(c("Semana_Num", "Archivo", "Mtime", "Size") %in% names(meta_base))
  meta_tbl <- if (meta_valid) {
    meta_base %>% mutate(Semana_Num = as.integer(Semana_Num))
  } else {
    tibble(Semana_Num = integer(0), Archivo = character(0), Mtime = numeric(0), Size = numeric(0))
  }
  
  sems_en_data <- if (!is.null(df_base) && is.data.frame(df_base) && nrow(df_base) > 0 && "Semana_Num" %in% names(df_base)) {
    unique(suppressWarnings(as.integer(df_base$Semana_Num)))
  } else {
    integer(0)
  }
  
  df_res <- if (!is.null(df_base) && is.data.frame(df_base)) df_base else tibble()
  cambio <- FALSE
  
  for (i in seq_along(archivos)) {
    sem_f   <- sems_arch[i]
    path_f  <- archivos[i]
    bn_f    <- basename(path_f)
    mtime_f <- as.numeric(finfo$mtime[i])
    size_f  <- as.numeric(finfo$size[i])
    if (is.na(mtime_f) || is.na(size_f)) next
    
    fila_meta <- meta_tbl %>% filter(Semana_Num == sem_f)
    tiene_meta <- nrow(fila_meta) > 0
    en_data    <- sem_f %in% sems_en_data
    
    # Re-parsear si: (a) forzado global o semana explícitamente forzada, (b) falta la semana en caché,
    # (c) cambió mtime/size en G:, o (d) aún no tenía metadatos registrados y es de las últimas 2 semanas
    debe_parsear <- isTRUE(forzar_reparse) ||
      (sem_f %in% semanas_forzar) ||
      !en_data ||
      (tiene_meta && (abs(mtime_f - as.numeric(fila_meta$Mtime[1])) > 2 || abs(size_f - as.numeric(fila_meta$Size[1])) > 0)) ||
      (!tiene_meta && sem_f >= (sem_en_curso - 2L))
    
    if (debe_parsear) {
      if (is.null(master_dni)) master_dni <- obtener_master_dni()
      message(sprintf("Sincronizando programación histórica Sem %d desde Red G: (%s)...", sem_f, bn_f))
      df_sem <- tryCatch(
        parse_archivo_programacion_con_colores(path_f, semana_override = sem_f, master_dni = master_dni),
        error = function(e) NULL
      )
      if (!is.null(df_sem) && nrow(df_sem) > 0) {
        df_sem <- df_sem %>% mutate(Origen = "Red G: (Histórico)")
        if (nrow(df_res) > 0 && "Semana_Num" %in% names(df_res)) {
          df_res <- df_res %>% filter(suppressWarnings(as.integer(Semana_Num)) != sem_f)
        }
        df_res <- bind_rows(df_res, df_sem)
        cambio <- TRUE
      }
    }
    
    # Actualizar/sembrar metadatos de este archivo
    nueva_meta <- tibble(Semana_Num = sem_f, Archivo = bn_f, Mtime = mtime_f, Size = size_f)
    if (!tiene_meta || debe_parsear) {
      meta_tbl <- bind_rows(meta_tbl %>% filter(Semana_Num != sem_f), nueva_meta)
      if (!tiene_meta) cambio <- TRUE
    }
  }
  
  if (cambio && nrow(df_res) > 0) {
    df_res <- df_res %>% arrange(desc(Semana_Num), Modulo, Turno, Valvula)
  }
  
  list(data = df_res, metadatos = meta_tbl %>% arrange(desc(Semana_Num)), cambio = cambio)
}

cargar_o_sincronizar_programaciones <- function(forzar_descarga_onedrive = FALSE, forzar_reparse = FALSE, semanas_forzar = integer(0)) {
  sem_en_curso <- obtener_semana_en_curso_lima()
  ruta_master_rdata <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Proyectos R/MASTER_datos_arandano_2026.RData"
  ruta_prog_estado  <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Proyectos R/estado_apps/CONTEO_programaciones_consolidadas.rds"
  
  # Carga instantánea desde MASTER_datos_arandano_2026.RData o CONTEO_programaciones_consolidadas.rds
  # cuando no se solicitó sincronización forzada (evita descargas redundantes al abrir la app)
  if (!isTRUE(forzar_descarga_onedrive) && !isTRUE(forzar_reparse) && length(semanas_forzar) == 0) {
    if (file.exists(ruta_master_rdata)) {
      env_m <- new.env(parent = emptyenv())
      ok_m <- tryCatch({ load(ruta_master_rdata, envir = env_m); TRUE }, error = function(e) FALSE)
      if (ok_m && exists("programaciones_consolidadas", envir = env_m)) {
        pc <- env_m$programaciones_consolidadas
        if (is.list(pc) && !is.null(pc$data) && nrow(pc$data) > 0) {
          tryCatch(saveRDS(pc, RUTA_CACHE_RDS), error = function(e) NULL)
          return(pc)
        }
      }
    }
    if (file.exists(ruta_prog_estado)) {
      pc_est <- tryCatch(readRDS(ruta_prog_estado), error = function(e) NULL)
      if (is.list(pc_est) && !is.null(pc_est$data) && nrow(pc_est$data) > 0 &&
          (sem_en_curso %in% suppressWarnings(as.integer(pc_est$data$Semana_Num)))) {
        tryCatch(saveRDS(pc_est, RUTA_CACHE_RDS), error = function(e) NULL)
        return(pc_est)
      }
    }
  }
  
  # En shinyapps.io / entorno sin caché local, descargar programaciones RDS desde ID público de Drive si existe
  if ((!file.exists(RUTA_CACHE_RDS) || forzar_reparse) && nzchar(IDS_DRIVE_CONTEO$programaciones_rds)) {
    descargar_archivo_drive_publico(IDS_DRIVE_CONTEO$programaciones_rds, RUTA_CACHE_RDS)
  }
  
  # Cargar siempre el caché existente para preservar semanas históricas al actualizar OneDrive
  cache_existente <- NULL
  if (file.exists(RUTA_CACHE_RDS)) {
    cache_existente <- tryCatch(readRDS(RUTA_CACHE_RDS), error = function(e) NULL)
  }
  
  falta_semana_actual <- is.null(cache_existente) ||
    !is.list(cache_existente) ||
    is.null(cache_existente$data) ||
    nrow(cache_existente$data) == 0 ||
    !(sem_en_curso %in% suppressWarnings(as.integer(cache_existente$data$Semana_Num)))
  
  debe_descargar <- isTRUE(forzar_descarga_onedrive) || isTRUE(falta_semana_actual)
  if (debe_descargar) {
    message(sprintf("Descargando semana en curso (Sem %d) desde OneDrive...", sem_en_curso))
    descargar_desde_onedrive()
  }
  
  master_dni_cache <- NULL
  
  # Si la descarga/reparse de OneDrive fue solicitada (o el caché aún no tiene la semana en curso), actualizar OneDrive
  if ((debe_descargar || isTRUE(forzar_reparse)) && file.exists(RUTA_ONEDRIVE_LOCAL)) {
    sem_od <- sem_en_curso
    message(sprintf("Actualizando datos de Semana en Curso (Sem %d) desde OneDrive con colores...", sem_od))
    master_dni_cache <- obtener_master_dni()
    df_actual <- parse_archivo_programacion_con_colores(RUTA_ONEDRIVE_LOCAL, semana_override = sem_od, master_dni = master_dni_cache)
    if (!is.null(df_actual) && nrow(df_actual) > 0) {
      df_actual <- df_actual %>% mutate(Origen = "OneDrive (Semana Actual)")
      hist_prev <- if (!is.null(cache_existente) && is.list(cache_existente) && !is.null(cache_existente$data) && nrow(cache_existente$data) > 0) {
        cache_existente$data %>%
          filter(Semana_Num != sem_od) %>%
          mutate(Origen = "Red G: (Histórico)")
      } else {
        tibble()
      }
      meta_prev <- if (!is.null(cache_existente) && is.list(cache_existente)) cache_existente$metadatos else tibble()
      sync_hist <- sincronizar_historico_red_g(
        df_base        = hist_prev,
        meta_base      = meta_prev,
        sem_en_curso   = sem_od,
        forzar_reparse = FALSE,
        master_dni     = master_dni_cache,
        semanas_forzar = semanas_forzar
      )
      data_actualizada <- bind_rows(df_actual, sync_hist$data) %>%
        arrange(desc(Semana_Num), Modulo, Turno, Valvula)
      resultado <- list(
        data = data_actualizada,
        metadatos = sync_hist$metadatos,
        resumen = list(
          semana_actual_onedrive = sem_od,
          total_semanas = length(unique(data_actualizada$Semana_Num)),
          total_filas = nrow(data_actualizada),
          total_trabajadores = length(unique(data_actualizada$Trabajador)),
          ultima_sync = Sys.time()
        )
      )
      saveRDS(resultado, RUTA_CACHE_RDS)
      return(resultado)
    }
  }
  
  if (!is.null(cache_existente) && is.list(cache_existente) && !is.null(cache_existente$data) && nrow(cache_existente$data) > 0) {
    if (is.null(cache_existente$resumen$semana_actual_onedrive)) {
      cache_existente$resumen$semana_actual_onedrive <- obtener_semana_actual_onedrive(cache_existente$data)
    }
    # Verificación rápida (~10ms) de archivos históricos nuevos o modificados en Red G:
    sync_hist <- sincronizar_historico_red_g(
      df_base        = cache_existente$data,
      meta_base      = cache_existente$metadatos,
      sem_en_curso   = sem_en_curso,
      forzar_reparse = FALSE,
      master_dni     = master_dni_cache
    )
    if (isTRUE(sync_hist$cambio)) {
      cache_existente$data <- sync_hist$data
      cache_existente$metadatos <- sync_hist$metadatos
      cache_existente$resumen$total_semanas <- length(unique(sync_hist$data$Semana_Num))
      cache_existente$resumen$total_filas <- nrow(sync_hist$data)
      cache_existente$resumen$total_trabajadores <- length(unique(sync_hist$data$Trabajador))
      cache_existente$resumen$ultima_sync <- Sys.time()
      saveRDS(cache_existente, RUTA_CACHE_RDS)
    }
    return(cache_existente)
  }
  
  # Si no hay caché, construir desde OneDrive local si existe (detectando dinámicamente su semana)
  if (!file.exists(RUTA_ONEDRIVE_LOCAL)) return(NULL)
  sem_od <- detectar_semana_archivo_onedrive(RUTA_ONEDRIVE_LOCAL)
  master_dni <- obtener_master_dni()
  df_actual <- parse_archivo_programacion_con_colores(RUTA_ONEDRIVE_LOCAL, semana_override = sem_od, master_dni = master_dni)
  if (!is.null(df_actual) && nrow(df_actual) > 0) {
    df_actual <- df_actual %>% mutate(Origen = "OneDrive (Semana Actual)")
  }
  
  resultado <- list(
    data = df_actual,
    metadatos = tibble(),
    resumen = list(
      semana_actual_onedrive = sem_od,
      total_semanas = length(unique(df_actual$Semana_Num)),
      total_filas = nrow(df_actual),
      total_trabajadores = length(unique(df_actual$Trabajador)),
      ultima_sync = Sys.time()
    )
  )
  saveRDS(resultado, RUTA_CACHE_RDS)
  resultado
}

# ==============================================================================
# MOTOR DE CONTEO HISTÓRICO & ESPEJO RDS (TEST / PRODUCCIÓN + SHINYAPPS.IO)
# ==============================================================================

# Sobrescribir siempre en el entorno activo (evita quedar atrapado con una versión vieja en .GlobalEnv de RStudio)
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

estandarizar_dataset_conteo <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  names(df) <- trimws(names(df))
  
  col_feval <- if ("Fecha de Evaluación" %in% names(df)) {
    "Fecha de Evaluación"
  } else if ("Fecha" %in% names(df)) {
    "Fecha"
  } else {
    names(df)[grepl("^fecha.*eval|evalua.*fecha", names(df), ignore.case = TRUE)][1]
  }
  col_freg  <- if ("Fecha de Registro" %in% names(df)) {
    "Fecha de Registro"
  } else if ("Evaluación Fecha" %in% names(df)) {
    "Evaluación Fecha"
  } else {
    names(df)[grepl("^fecha.*reg|evaluaci[oó]n.*fecha", names(df), ignore.case = TRUE)][1]
  }
  col_fsub  <- names(df)[grepl("^fecha.*sub", names(df), ignore.case = TRUE)][1]
  col_dni   <- names(df)[grepl("^dni", names(df), ignore.case = TRUE)][1]
  col_nom   <- names(df)[grepl("^nom", names(df), ignore.case = TRUE)][1]
  col_mod   <- names(df)[grepl("^modul", names(df), ignore.case = TRUE)][1]
  col_tur   <- names(df)[grepl("^turno", names(df), ignore.case = TRUE)][1]
  col_val   <- names(df)[grepl("^valv", names(df), ignore.case = TRUE)][1]
  col_var   <- names(df)[grepl("^varie", names(df), ignore.case = TRUE)][1]
  col_pto   <- names(df)[grepl("^punto", names(df), ignore.case = TRUE)][1]
  col_obs   <- names(df)[grepl("^observa", names(df), ignore.case = TRUE)][1]
  
  posibles_lab <- names(df)[grepl("evalua|labor|tipo.*eval", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)]
  col_lab   <- if (length(posibles_lab) > 0) posibles_lab[1] else NA_character_
  
  col_bot   <- names(df)[grepl("boton", names(df), ignore.case = TRUE)][1]
  col_flo   <- names(df)[grepl("^flor(es)?$", names(df), ignore.case = TRUE)][1]
  col_bpeq  <- names(df)[grepl("peque", names(df), ignore.case = TRUE)][1]
  col_bgra  <- names(df)[grepl("grande|verde", names(df), ignore.case = TRUE)][1]
  col_fase1 <- names(df)[grepl("fase.*1|fase1", names(df), ignore.case = TRUE)][1]
  col_fase2 <- names(df)[grepl("fase.*2|fase2", names(df), ignore.case = TRUE)][1]
  col_bcrem <- names(df)[grepl("crema", names(df), ignore.case = TRUE)][1]
  col_bmad  <- names(df)[grepl("madur", names(df), ignore.case = TRUE)][1]
  col_bcos  <- names(df)[grepl("cosech", names(df), ignore.case = TRUE)][1]
  col_yem   <- names(df)[grepl("yema", names(df), ignore.case = TRUE)][1]
  col_mues  <- names(df)[grepl("^muestras?$", names(df), ignore.case = TRUE)][1]
  col_mflo  <- names(df)[grepl("^mflores$", names(df), ignore.case = TRUE)][1]
  col_mfas  <- names(df)[grepl("^mfases$", names(df), ignore.case = TRUE)][1]
  
  f_eval_raw <- if (!is.na(col_feval)) df[[col_feval]] else character(nrow(df))
  f_eval_d   <- extraer_solo_fecha(f_eval_raw)
  f_eval_txt <- if (!is.na(col_feval) && !inherits(df[[col_feval]], c("Date", "POSIXt"))) {
    as.character(df[[col_feval]])
  } else {
    ifelse(!is.na(f_eval_d), format(f_eval_d, "%d/%m/%Y"), "")
  }
  f_reg_txt  <- if (!is.na(col_freg)) as.character(df[[col_freg]]) else f_eval_txt
  f_sub_txt  <- if (!is.na(col_fsub)) as.character(df[[col_fsub]]) else f_eval_txt
  
  dni_vals <- if (!is.na(col_dni)) {
    d_raw <- df[[col_dni]]
    d_num <- suppressWarnings(as.numeric(d_raw))
    dplyr::if_else(!is.na(d_num), as.character(as.integer(d_num)), trimws(as.character(d_raw)))
  } else ""
  
  nom_vals <- if (!is.na(col_nom)) trimws(as.character(df[[col_nom]])) else ""
  
  mod_raw <- if (!is.na(col_mod)) df[[col_mod]] else ""
  tur_raw <- if (!is.na(col_tur)) df[[col_tur]] else 1
  mod_norm <- normalizar_modulo_acp(mod_raw, tur_raw, es_camp_2026 = TRUE)
  
  tur_vals <- if (!is.na(col_tur)) suppressWarnings(as.numeric(df[[col_tur]])) else NA_real_
  val_vals <- if (!is.na(col_val)) suppressWarnings(as.numeric(df[[col_val]])) else NA_real_
  var_vals <- if (!is.na(col_var)) trimws(as.character(df[[col_var]])) else ""
  pto_vals <- if (!is.na(col_pto)) suppressWarnings(as.integer(df[[col_pto]])) else 1L
  obs_vals <- if (!is.na(col_obs)) {
    v_o <- trimws(as.character(df[[col_obs]]))
    ifelse(is.na(v_o) | v_o == "NA", "", v_o)
  } else rep("", nrow(df))
  
  lab_raw <- if (!is.na(col_lab)) tolower(trimws(as.character(df[[col_lab]]))) else ""
  lab_vals <- dplyr::case_when(
    grepl("fases", lab_raw)  ~ "Conteo de Fases",
    grepl("flores", lab_raw) ~ "Conteo de Flores",
    TRUE ~ trimws(as.character(df[[col_lab]]))
  )
  
  sem_vals <- if ("Semana_Num" %in% names(df)) {
    as.integer(df[["Semana_Num"]])
  } else if ("Semana" %in% names(df)) {
    as.integer(gsub("\\D+", "", as.character(df[["Semana"]])))
  } else {
    as.integer(lubridate::isoweek(f_eval_d))
  }
  sem_vals <- ifelse(is.na(sem_vals) & !is.na(f_eval_d), as.integer(lubridate::isoweek(f_eval_d)), sem_vals)
  
  num_clean <- function(col_n) {
    if (!is.na(col_n) && col_n %in% names(df)) {
      v <- suppressWarnings(as.numeric(df[[col_n]]))
      v[is.na(v)] <- 0
      v
    } else {
      rep(0, nrow(df))
    }
  }
  
  v_bot   <- num_clean(col_bot)
  v_flo   <- num_clean(col_flo)
  v_bpeq  <- num_clean(col_bpeq)
  v_bgra  <- num_clean(col_bgra)
  v_fase1 <- num_clean(col_fase1)
  v_fase2 <- num_clean(col_fase2)
  v_bcrem <- num_clean(col_bcrem)
  v_bmad  <- num_clean(col_bmad)
  v_bcos  <- num_clean(col_bcos)
  v_yem   <- num_clean(col_yem)
  v_mues  <- num_clean(col_mues)
  if (all(v_mues == 0)) {
    v_mf <- num_clean(col_mflo)
    v_ma <- num_clean(col_mfas)
    v_mues <- dplyr::if_else(lab_vals == "Conteo de Fases", v_ma, v_mf)
  }
  tot_org <- round(v_bot + v_flo + v_bpeq + v_bgra + v_fase1 + v_fase2 + v_bcrem + v_bmad + v_bcos, 1)
  
  out <- tibble(
    `Fecha de Evaluación` = f_eval_txt,
    `Fecha de Registro`   = f_reg_txt,
    `Fecha de Subida`     = f_sub_txt,
    DNI                   = dni_vals,
    Nombres               = nom_vals,
    Modulo                = as.character(mod_norm),
    Turno                 = tur_vals,
    Valvula               = val_vals,
    Variedad              = var_vals,
    Punto                 = pto_vals,
    `Evaluación`          = lab_vals,
    `Botones Florales`    = v_bot,
    Flores                = v_flo,
    `Bayas Pequeñas`      = v_bpeq,
    `Bayas Grandes Verdes`= v_bgra,
    `Fase 1`              = v_fase1,
    `Fase 2`              = v_fase2,
    `Bayas Cremas`        = v_bcrem,
    `Bayas Maduras`       = v_bmad,
    `Bayas Cosechables`   = v_bcos,
    `Yemas Hinchadas`     = v_yem,
    `Muestra`             = v_mues,
    `TOTAL ORGANOS`       = tot_org,
    `Observación`         = obs_vals,
    Semana_Num            = sem_vals
  )
  
  out %>% filter(`Evaluación` %in% c("Conteo de Flores", "Conteo de Fases"))
}

normalizar_conteo_bd <- function(df) {
  estandarizar_dataset_conteo(df)
}

# Leer hoja BD desde un archivo Excel copiando primero a temporal local (evita latencia sobre Red G:)
leer_hoja_bd_desde_excel <- function(ruta_excel) {
  if (is.null(ruta_excel) || !file.exists(ruta_excel)) {
    stop(paste("No se encontró el archivo Excel:", ruta_excel))
  }
  tmp_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp_xlsx), add = TRUE)
  ok_cp <- file.copy(ruta_excel, tmp_xlsx, overwrite = TRUE)
  ruta_lectura <- if (isTRUE(ok_cp)) tmp_xlsx else ruta_excel
  
  df_raw <- suppressMessages(readxl::read_excel(ruta_lectura, sheet = "BD"))
  
  # Reparar posibles celdas de Fecha guardadas como texto que readxl convierte a NA
  if ("Fecha" %in% names(df_raw) && "Evaluación Fecha" %in% names(df_raw)) {
    na_f <- is.na(df_raw$Fecha)
    if (any(na_f)) {
      fechas_rec <- extraer_solo_fecha(df_raw$`Evaluación Fecha`[na_f])
      ok_rec <- !is.na(fechas_rec)
      if (any(ok_rec)) {
        idx_fix <- which(na_f)[ok_rec]
        df_raw$Fecha[idx_fix] <- as.POSIXct(as.character(fechas_rec[ok_rec]), tz = "UTC")
      }
    }
  }
  df_raw
}

# Guardar RDS espejo completo (34 columnas exactas de BD):
# - En local con Unidad G:: guarda local + copia a Drive G:
# - En shinyapps.io (sin G:) con access_token de Google: guarda local + sube directo a Google Drive vía API v3
guardar_rds_espejo <- function(df_bd,
                               ruta_local = RUTA_CONTEO_RDS_LOCAL,
                               ruta_drive = RUTA_CONTEO_RDS_DRIVE_G,
                               access_token = NULL,
                               subir_drive_api = FALSE) {
  if (is.null(df_bd) || nrow(df_bd) == 0) return(invisible(NULL))
  saveRDS(df_bd, ruta_local)
  
  tiene_drive_g <- dir.exists(DIR_CONTEO_DRIVE_G)
  if (tiene_drive_g) {
    tryCatch(file.copy(ruta_local, ruta_drive, overwrite = TRUE), error = function(e) NULL)
  } else if ((isTRUE(subir_drive_api) || !tiene_drive_g) &&
             !is.null(access_token) && nzchar(trimws(access_token)) &&
             nzchar(ID_DRIVE_RDS_ACTIVO)) {
    res_up <- subir_archivo_drive_autenticado(
      id_archivo   = ID_DRIVE_RDS_ACTIVO,
      ruta_local   = ruta_local,
      access_token = access_token,
      mime_type    = "application/octet-stream"
    )
    if (!isTRUE(res_up$success)) {
      warning(paste("[DRIVE API RDS]", res_up$message))
    }
  }
  invisible(df_bd)
}

# 1. Asegurar la existencia del archivo Excel de prueba sin tocar producción
asegurar_archivo_conteo_test <- function(origen = RUTA_CONTEO_HISTORICO_EXCEL, destino = RUTA_CONTEO_TEST_EXCEL) {
  if (!file.exists(destino)) {
    if (!file.exists(origen)) {
      stop(paste("No se encontró el archivo de producción original:", origen))
    }
    message("Clonando Conteo_de_Fruta_2026.xlsx a Conteo_de_Fruta_test.xlsx para entorno seguro...")
    ok <- file.copy(origen, destino)
    if (!ok) stop(paste("No se pudo copiar el archivo de producción a:", destino))
  }
  return(TRUE)
}

# 1B. Refrescar manualmente el entorno TEST desde Producción (sobrescribe Conteo_de_Fruta_test.xlsx + conteo_bd_test.rds)
# modo_corte:
#   - "completo"            : copia íntegra desde Conteo_de_Fruta_2026.xlsx
#   - "dia_anterior"        : excluye el último día registrado en producción (ej. si hay hasta Miércoles, deja hasta Martes)
#   - "fecha_personalizada" : conserva registros con Fecha <= fecha_corte
refrescar_entorno_test_desde_produccion <- function(origen = RUTA_CONTEO_HISTORICO_EXCEL,
                                                    destino_excel = RUTA_CONTEO_TEST_EXCEL,
                                                    ruta_rds_local = RUTA_CONTEO_RDS_LOCAL,
                                                    ruta_rds_drive = RUTA_CONTEO_RDS_DRIVE_G,
                                                    access_token = NULL,
                                                    modo_corte = "completo",
                                                    fecha_corte = NULL) {
  if (isTRUE(ES_ENTORNO_PROD)) {
    return(list(success = FALSE, message = "Esta acción solo está habilitada en el entorno TEST."))
  }
  if (!dir.exists(DIR_CONTEO_DRIVE_G) || !file.exists(origen)) {
    return(list(
      success = FALSE,
      message = paste0("No se encontró el archivo fuente en Unidad G: (", origen, "). Verifica que Google Drive esté montado.")
    ))
  }
  
  tmp_copy <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp_copy), add = TRUE)
  
  ok_tmp <- tryCatch(file.copy(origen, tmp_copy, overwrite = TRUE), error = function(e) FALSE)
  if (!isTRUE(ok_tmp) || !file.exists(tmp_copy)) {
    return(list(success = FALSE, message = "No se pudo leer Conteo_de_Fruta_2026.xlsx desde la Unidad G:."))
  }
  
  # Leer hoja BD desde la copia temporal local
  df_bd <- tryCatch(leer_hoja_bd_desde_excel(tmp_copy), error = function(e) {
    stop(paste("Error leyendo hoja BD del archivo clonado:", e$message))
  })
  if (is.null(df_bd) || nrow(df_bd) == 0) {
    return(list(success = FALSE, message = "La hoja BD de Conteo_de_Fruta_2026.xlsx está vacía o no se pudo leer."))
  }
  
  # Aplicar corte de fecha si fue solicitado (sin tocar jamás el archivo de producción)
  n_original <- nrow(df_bd)
  n_excluidas <- 0L
  etiqueta_corte <- ""
  
  modo_corte <- tolower(trimws(as.character(if (is.null(modo_corte)) "completo" else modo_corte)))
  if (modo_corte %in% c("dia_anterior", "fecha_personalizada")) {
    fechas_bd <- if ("Fecha" %in% names(df_bd)) extraer_solo_fecha(df_bd$Fecha) else rep(as.Date(NA), nrow(df_bd))
    if (all(is.na(fechas_bd)) && "Evaluación Fecha" %in% names(df_bd)) {
      fechas_bd <- extraer_solo_fecha(df_bd$`Evaluación Fecha`)
    }
    fechas_validas <- fechas_bd[!is.na(fechas_bd)]
    if (length(fechas_validas) > 0) {
      max_f <- max(fechas_validas)
      keep_mask <- rep(TRUE, nrow(df_bd))
      if (identical(modo_corte, "dia_anterior")) {
        keep_mask <- is.na(fechas_bd) | (fechas_bd < max_f)
        fechas_rest <- fechas_bd[keep_mask & !is.na(fechas_bd)]
        f_hasta <- if (length(fechas_rest) > 0) max(fechas_rest) else (max_f - 1L)
        etiqueta_corte <- sprintf(" · corte hasta %s (excluido %s: %s filas)", format(f_hasta, "%d/%m/%Y"), format(max_f, "%d/%m/%Y"), format(sum(!keep_mask), big.mark = ","))
      } else if (identical(modo_corte, "fecha_personalizada")) {
        fc <- suppressWarnings(as.Date(fecha_corte))
        if (!is.na(fc)) {
          keep_mask <- is.na(fechas_bd) | (fechas_bd <= fc)
          etiqueta_corte <- sprintf(" · corte hasta %s (%s filas excluidas)", format(fc, "%d/%m/%Y"), format(sum(!keep_mask), big.mark = ","))
        }
      }
      
      n_excluidas <- sum(!keep_mask)
      if (n_excluidas > 0L) {
        if (sum(keep_mask) == 0L) {
          return(list(success = FALSE, message = "El corte de fecha seleccionado dejaría la base TEST vacía. Elige una fecha posterior."))
        }
        excl_idx <- which(!keep_mask)
        df_bd_filtrado <- df_bd[keep_mask, , drop = FALSE]
        
        # Actualizar también la hoja BD de la copia temporal de Excel para mantener 100% consistencia con el RDS
        wb <- openxlsx::loadWorkbook(tmp_copy)
        ws_idx <- which(wb$sheet_names == "BD")
        if (length(ws_idx) == 0) {
          stop("La hoja 'BD' no existe en el libro clonado.")
        }
        n_keep <- nrow(df_bd_filtrado)
        es_cola_contigua <- identical(as.integer(excl_idx), as.integer((n_keep + 1L):n_original))
        if (!es_cola_contigua) {
          openxlsx::writeData(
            wb,
            sheet    = "BD",
            x        = df_bd_filtrado,
            startRow = 2L,
            colNames = FALSE
          )
        }
        openxlsx::deleteData(
          wb,
          sheet      = "BD",
          cols       = seq_len(ncol(df_bd)),
          rows       = (n_keep + 2L):(n_original + 1L),
          gridExpand = TRUE
        )
        openxlsx::saveWorkbook(wb, tmp_copy, overwrite = TRUE)
        df_bd <- df_bd_filtrado
      }
    }
  }
  
  # Sobrescribir la copia de prueba en Drive G: (sin modificar jamás el original)
  ok_dest <- tryCatch(file.copy(tmp_copy, destino_excel, overwrite = TRUE), error = function(e) FALSE)
  if (!isTRUE(ok_dest)) {
    return(list(
      success = FALSE,
      message = paste0("No se pudo sobrescribir ", basename(destino_excel), ". Verifica que no esté abierto en Excel.")
    ))
  }
  
  guardar_rds_espejo(
    df_bd        = df_bd,
    ruta_local   = ruta_rds_local,
    ruta_drive   = ruta_rds_drive,
    access_token = access_token
  )
  
  df_std <- normalizar_conteo_bd(df_bd)
  sems_u <- sort(unique(na.omit(df_std$Semana_Num)))
  
  list(
    success      = TRUE,
    df_bd        = df_bd,
    df_std       = df_std,
    n_filas      = nrow(df_bd),
    n_excluidas  = n_excluidas,
    semanas      = sems_u,
    message      = sprintf(
      "Se actualizaron %s y %s desde producción (%s filas, hasta Sem %s%s).",
      basename(destino_excel),
      basename(ruta_rds_local),
      format(nrow(df_bd), big.mark = ","),
      if (length(sems_u) > 0) as.character(max(sems_u)) else "-",
      etiqueta_corte
    )
  )
}

# 1C. Comparar registros BD de TEST (subido/editado) contra Producción (corregido) para una fecha dada
comparar_bd_test_vs_produccion <- function(df_prod, df_test, fecha_sel = NULL) {
  vacio_res <- list(
    resumen = list(
      n_prod = 0L, n_test = 0L, n_exactos = 0L,
      n_diferencias = 0L, n_faltantes = 0L, n_sobrantes = 0L,
      n_pendientes = 0L, pct_coincidencia = 0
    ),
    df_diferencias = tibble(),
    df_faltantes   = tibble(),
    df_sobrantes   = tibble(),
    df_exactos     = tibble()
  )
  
  filtrar_fecha <- function(df, f_obj) {
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(tibble())
    if (is.null(f_obj) || is.na(f_obj)) return(as_tibble(df))
    f_col <- if ("Fecha" %in% names(df)) extraer_solo_fecha(df$Fecha) else rep(as.Date(NA), nrow(df))
    if (all(is.na(f_col)) && "Evaluación Fecha" %in% names(df)) {
      f_col <- extraer_solo_fecha(df$`Evaluación Fecha`)
    }
    as_tibble(df[!is.na(f_col) & f_col == as.Date(f_obj), , drop = FALSE])
  }
  
  norm_dni <- function(v) {
    s <- trimws(as.character(v))
    s[is.na(s)] <- ""
    s <- sub("\\.0+$", "", s)
    sub("^0+", "", s)
  }
  
  norm_num <- function(v) {
    x <- suppressWarnings(as.numeric(v))
    x[is.na(x)] <- 0
    round(x, 4)
  }
  
  get_col_chr <- function(df, nm) {
    if (nm %in% names(df)) {
      v <- trimws(as.character(df[[nm]]))
      v[is.na(v)] <- ""
      v
    } else rep("", nrow(df))
  }
  
  get_col_num <- function(df, nm) {
    if (nm %in% names(df)) norm_num(df[[nm]]) else rep(0, nrow(df))
  }
  
  p_df <- filtrar_fecha(df_prod, fecha_sel)
  t_df <- filtrar_fecha(df_test, fecha_sel)
  
  n_p <- nrow(p_df)
  n_t <- nrow(t_df)
  if (n_p == 0L && n_t == 0L) return(vacio_res)
  
  hacer_claves_occ <- function(df) {
    if (nrow(df) == 0L) return(list(base = character(0), occ = character(0)))
    k_base <- generar_clave_conteo_bd(df)
    occ_n  <- stats::ave(seq_along(k_base), k_base, FUN = seq_along)
    list(base = k_base, occ = paste0(k_base, "__#", occ_n))
  }
  
  kp <- hacer_claves_occ(p_df)
  kt <- hacer_claves_occ(t_df)
  
  p_df$.key_base <- kp$base
  p_df$.key_occ  <- kp$occ
  t_df$.key_base <- kt$base
  t_df$.key_occ  <- kt$occ
  
  keys_common <- intersect(p_df$.key_occ, t_df$.key_occ)
  keys_only_p <- setdiff(p_df$.key_occ, t_df$.key_occ)
  keys_only_t <- setdiff(t_df$.key_occ, p_df$.key_occ)
  
  cols_num_cmp <- c(
    "Botones Florales", "Flores", "Bayas Pequeñas", "Bayas Grandes Verdes",
    "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras", "Bayas Cosechables",
    "Yemas Hinchadas", "Plantas Productivas", "Plantas No Productivas",
    "Muestra", "TOTAL ORGANOS", "Total plantas"
  )
  
  # 1. Comparar coincidencias por clave
  df_dif <- tibble()
  df_exa <- tibble()
  if (length(keys_common) > 0L) {
    idx_p <- match(keys_common, p_df$.key_occ)
    idx_t <- match(keys_common, t_df$.key_occ)
    pp <- p_df[idx_p, , drop = FALSE]
    tt <- t_df[idx_t, , drop = FALSE]
    
    n_c <- length(keys_common)
    diffs_txt <- rep("", n_c)
    tiene_diff <- rep(FALSE, n_c)
    
    # Comparar DNI
    dni_p <- norm_dni(get_col_chr(pp, "DNI"))
    dni_t <- norm_dni(get_col_chr(tt, "DNI"))
    dif_dni <- dni_p != dni_t
    if (any(dif_dni)) {
      tiene_diff[dif_dni] <- TRUE
      diffs_txt[dif_dni] <- paste0("DNI: ", dni_t[dif_dni], " → ", dni_p[dif_dni])
    }
    
    # Comparar columnas numéricas de conteo
    for (cn in cols_num_cmp) {
      vp <- get_col_num(pp, cn)
      vt <- get_col_num(tt, cn)
      d_m <- abs(vp - vt) > 1e-4
      if (any(d_m)) {
        tiene_diff[d_m] <- TRUE
        frag <- paste0(cn, ": ", vt[d_m], " → ", vp[d_m])
        diffs_txt[d_m] <- ifelse(nzchar(diffs_txt[d_m]), paste(diffs_txt[d_m], frag, sep = " | "), frag)
      }
    }
    
    construir_tabla_match <- function(mask, incluir_diff = TRUE) {
      if (!any(mask)) return(tibble())
      ii <- which(mask)
      base_tbl <- tibble(
        Fecha                = as.character(extraer_solo_fecha(pp$Fecha[ii])),
        Módulo               = get_col_chr(pp, "Modulo")[ii],
        Turno                = get_col_chr(pp, "Turno")[ii],
        Válvula              = get_col_chr(pp, "Valvula")[ii],
        Variedad             = get_col_chr(pp, "VARIEDAD")[ii],
        Punto                = get_col_chr(pp, "Punto")[ii],
        Labor                = get_col_chr(pp, "Tipo de Evaluación")[ii],
        `DNI (Test)`         = dni_t[ii],
        `DNI (Prod)`         = dni_p[ii],
        Evaluador            = get_col_chr(pp, "Nombres")[ii],
        `Órganos (Test)`     = get_col_num(tt, "TOTAL ORGANOS")[ii],
        `Órganos (Prod)`     = get_col_num(pp, "TOTAL ORGANOS")[ii]
      )
      if (incluir_diff) {
        base_tbl$`Diferencias (Test → Prod)` <- diffs_txt[ii]
      }
      base_tbl
    }
    
    df_dif <- construir_tabla_match(tiene_diff, incluir_diff = TRUE)
    df_exa <- construir_tabla_match(!tiene_diff, incluir_diff = FALSE)
  }
  
  # 2. Faltantes en TEST (están en Producción)
  df_fal <- if (length(keys_only_p) > 0L) {
    pf <- p_df[match(keys_only_p, p_df$.key_occ), , drop = FALSE]
    tibble(
      Fecha          = as.character(extraer_solo_fecha(pf$Fecha)),
      Módulo         = get_col_chr(pf, "Modulo"),
      Turno          = get_col_chr(pf, "Turno"),
      Válvula        = get_col_chr(pf, "Valvula"),
      Variedad       = get_col_chr(pf, "VARIEDAD"),
      Punto          = get_col_chr(pf, "Punto"),
      Labor          = get_col_chr(pf, "Tipo de Evaluación"),
      DNI            = norm_dni(get_col_chr(pf, "DNI")),
      Evaluador      = get_col_chr(pf, "Nombres"),
      `Total Órganos`= get_col_num(pf, "TOTAL ORGANOS"),
      `Total Plantas`= get_col_num(pf, "Total plantas"),
      Muestra        = get_col_num(pf, "Muestra"),
      Observación    = get_col_chr(pf, "Observación")
    )
  } else tibble()
  
  # 3. Sobrantes / Extra en TEST (no están en Producción)
  df_sob <- if (length(keys_only_t) > 0L) {
    tf <- t_df[match(keys_only_t, t_df$.key_occ), , drop = FALSE]
    es_dup_clave <- tf$.key_base %in% p_df$.key_base
    tibble(
      Fecha             = as.character(extraer_solo_fecha(tf$Fecha)),
      Módulo            = get_col_chr(tf, "Modulo"),
      Turno             = get_col_chr(tf, "Turno"),
      Válvula           = get_col_chr(tf, "Valvula"),
      Variedad          = get_col_chr(tf, "VARIEDAD"),
      Punto             = get_col_chr(tf, "Punto"),
      Labor             = get_col_chr(tf, "Tipo de Evaluación"),
      DNI               = norm_dni(get_col_chr(tf, "DNI")),
      Evaluador         = get_col_chr(tf, "Nombres"),
      `Total Órganos`   = get_col_num(tf, "TOTAL ORGANOS"),
      `Total Plantas`   = get_col_num(tf, "Total plantas"),
      Muestra           = get_col_num(tf, "Muestra"),
      `Motivo Probable` = ifelse(es_dup_clave, "Posible duplicado en TEST", "No existe en Prod (ubicación/labor distinta o eliminado)")
    )
  } else tibble()
  
  n_ex  <- nrow(df_exa)
  n_di  <- nrow(df_dif)
  n_fa  <- nrow(df_fal)
  n_so  <- nrow(df_sob)
  n_pen <- n_di + n_fa + n_so
  pct_c <- if (n_p > 0L) round(100 * n_ex / n_p, 1) else if (n_t == 0L) 100 else 0
  
  list(
    resumen = list(
      n_prod           = n_p,
      n_test           = n_t,
      n_exactos        = n_ex,
      n_diferencias    = n_di,
      n_faltantes      = n_fa,
      n_sobrantes      = n_so,
      n_pendientes     = n_pen,
      pct_coincidencia = pct_c
    ),
    df_diferencias = df_dif,
    df_faltantes   = df_fal,
    df_sobrantes   = df_sob,
    df_exactos     = df_exa
  )
}

# Cargar el RDS espejo activo (34 columnas exactas de BD):
# Prioridad:
#   1) En local con Drive G: -> sincroniza si el RDS de Drive G: es más reciente
#   2) En shinyapps.io (sin G:) -> descarga desde Google Drive (API autenticada o ID público)
#   3) RDS local empaquetado (conteo_bd_test.rds / conteo_bd_produccion.rds)
#   4) Fallback -> construye el RDS desde el Excel activo
cargar_bd_espejo_rds <- function(forzar_descarga = FALSE, forzar_desde_excel = FALSE, access_token = NULL) {
  tiene_drive_g <- dir.exists(DIR_CONTEO_DRIVE_G)
  
  # Reconstrucción explícita desde el Excel activo
  if (isTRUE(forzar_desde_excel)) {
    if (!ES_ENTORNO_PROD && tiene_drive_g && !file.exists(RUTA_CONTEO_TEST_EXCEL) && file.exists(RUTA_CONTEO_HISTORICO_EXCEL)) {
      asegurar_archivo_conteo_test()
    }
    if (file.exists(RUTA_CONTEO_EXCEL_ACTIVO)) {
      message(sprintf("[%s] Reconstruyendo espejo RDS desde %s...", ETIQUETA_ENTORNO_CONTEO, NOMBRE_EXCEL_ACTIVO))
      df_bd <- leer_hoja_bd_desde_excel(RUTA_CONTEO_EXCEL_ACTIVO)
      guardar_rds_espejo(df_bd, access_token = access_token)
      return(df_bd)
    } else if (nzchar(ID_DRIVE_EXCEL_ACTIVO)) {
      tmp_xl <- tempfile(fileext = ".xlsx")
      on.exit(unlink(tmp_xl), add = TRUE)
      if (descargar_archivo_drive_autenticado(ID_DRIVE_EXCEL_ACTIVO, tmp_xl, access_token = access_token, min_bytes = 50000)) {
        df_bd <- leer_hoja_bd_desde_excel(tmp_xl)
        guardar_rds_espejo(df_bd, access_token = access_token)
        return(df_bd)
      }
    }
  }
  
  # 1. Local con Unidad G: verificar si el espejo RDS en Drive G: es más reciente que el local
  if (tiene_drive_g && file.exists(RUTA_CONTEO_RDS_DRIVE_G)) {
    if (!file.exists(RUTA_CONTEO_RDS_LOCAL) || isTRUE(forzar_descarga)) {
      file.copy(RUTA_CONTEO_RDS_DRIVE_G, RUTA_CONTEO_RDS_LOCAL, overwrite = TRUE)
    } else {
      info_g <- file.info(RUTA_CONTEO_RDS_DRIVE_G)
      info_l <- file.info(RUTA_CONTEO_RDS_LOCAL)
      if (!is.na(info_g$mtime) && !is.na(info_l$mtime) && info_g$mtime > info_l$mtime) {
        file.copy(RUTA_CONTEO_RDS_DRIVE_G, RUTA_CONTEO_RDS_LOCAL, overwrite = TRUE)
      }
    }
  }
  
  # 2. Entorno nube (shinyapps.io sin G:) o descarga forzada desde Google Drive (API autenticada / ID público)
  if (nzchar(ID_DRIVE_RDS_ACTIVO) && (!tiene_drive_g || isTRUE(forzar_descarga) || !file.exists(RUTA_CONTEO_RDS_LOCAL))) {
    descargar_archivo_drive_autenticado(ID_DRIVE_RDS_ACTIVO, RUTA_CONTEO_RDS_LOCAL, access_token = access_token, min_bytes = 10000)
  }
  
  # 3. Lectura instantánea del RDS espejo local (~0.15s)
  if (file.exists(RUTA_CONTEO_RDS_LOCAL)) {
    df_rds <- tryCatch(readRDS(RUTA_CONTEO_RDS_LOCAL), error = function(e) NULL)
    if (!is.null(df_rds) && is.data.frame(df_rds) && nrow(df_rds) > 0) {
      return(df_rds)
    }
  }
  
  # 4. Fallback: construir RDS espejo desde el Excel activo (o desde el original clonándolo en test)
  if (tiene_drive_g) {
    if (!ES_ENTORNO_PROD && !file.exists(RUTA_CONTEO_TEST_EXCEL) && file.exists(RUTA_CONTEO_HISTORICO_EXCEL)) {
      asegurar_archivo_conteo_test()
    }
    ruta_fuente <- if (file.exists(RUTA_CONTEO_EXCEL_ACTIVO)) RUTA_CONTEO_EXCEL_ACTIVO else RUTA_CONTEO_HISTORICO_EXCEL
    if (file.exists(ruta_fuente)) {
      message(sprintf("[%s] Generando espejo RDS inicial (%s) desde %s...", ETIQUETA_ENTORNO_CONTEO, NOMBRE_RDS_ACTIVO, basename(ruta_fuente)))
      df_bd <- leer_hoja_bd_desde_excel(ruta_fuente)
      guardar_rds_espejo(df_bd, access_token = access_token)
      return(df_bd)
    }
  }
  
  # 5. Fallback nube vía ID del Excel si no se configuró el ID del RDS
  if (nzchar(ID_DRIVE_EXCEL_ACTIVO)) {
    tmp_xl <- tempfile(fileext = ".xlsx")
    on.exit(unlink(tmp_xl), add = TRUE)
    if (descargar_archivo_drive_autenticado(ID_DRIVE_EXCEL_ACTIVO, tmp_xl, access_token = access_token, min_bytes = 50000)) {
      df_bd <- leer_hoja_bd_desde_excel(tmp_xl)
      guardar_rds_espejo(df_bd, access_token = access_token)
      return(df_bd)
    }
  }
  
  NULL
}

cargar_o_sincronizar_conteo_historico <- function(forzar_reparse = FALSE, access_token = NULL) {
  df_bd <- cargar_bd_espejo_rds(forzar_descarga = forzar_reparse, forzar_desde_excel = FALSE, access_token = access_token)
  if (is.null(df_bd) || nrow(df_bd) == 0) return(NULL)
  normalizar_conteo_bd(df_bd)
}

# ==============================================================================
# MOTOR DE CONSOLIDACIÓN EN ESPEJO RDS + VOLCADO FINAL A EXCEL (TEST / PROD)
# ==============================================================================

# 2. Mapear reporte diario de conteo subido a las 34 columnas exactas de hoja BD
mapear_reporte_a_bd_acp <- function(df_input) {
  if (is.null(df_input) || nrow(df_input) == 0) return(tibble())
  
  names(df_input) <- trimws(names(df_input))
  
  col_feval <- if ("Fecha de Evaluación" %in% names(df_input)) {
    "Fecha de Evaluación"
  } else if ("Fecha" %in% names(df_input)) {
    "Fecha"
  } else {
    names(df_input)[grepl("^fecha.*eval|^fecha$", names(df_input), ignore.case = TRUE)][1]
  }
  col_freg  <- if ("Fecha de Registro" %in% names(df_input)) {
    "Fecha de Registro"
  } else if ("Evaluación Fecha" %in% names(df_input)) {
    "Evaluación Fecha"
  } else {
    names(df_input)[grepl("^fecha.*reg|evaluaci[oó]n.*fecha", names(df_input), ignore.case = TRUE)][1]
  }
  col_fsub  <- names(df_input)[grepl("^fecha.*sub", names(df_input), ignore.case = TRUE)][1]
  col_dni   <- names(df_input)[grepl("^dni", names(df_input), ignore.case = TRUE)][1]
  col_nom   <- names(df_input)[grepl("^nom", names(df_input), ignore.case = TRUE)][1]
  col_mod   <- names(df_input)[grepl("^modul", names(df_input), ignore.case = TRUE)][1]
  col_tur   <- names(df_input)[grepl("^turno", names(df_input), ignore.case = TRUE)][1]
  col_val   <- names(df_input)[grepl("^valv", names(df_input), ignore.case = TRUE)][1]
  col_var   <- names(df_input)[grepl("^varie", names(df_input), ignore.case = TRUE)][1]
  col_pto   <- names(df_input)[grepl("^punto", names(df_input), ignore.case = TRUE)][1]
  col_eval  <- names(df_input)[grepl("^evalua|^labor|tipo.*eval", names(df_input), ignore.case = TRUE) & !grepl("fecha", names(df_input), ignore.case = TRUE)][1]
  
  col_bot   <- names(df_input)[grepl("boton", names(df_input), ignore.case = TRUE)][1]
  col_flo   <- names(df_input)[grepl("^flor(es)?$", names(df_input), ignore.case = TRUE)][1]
  col_bpeq  <- names(df_input)[grepl("peque", names(df_input), ignore.case = TRUE)][1]
  col_bgra  <- names(df_input)[grepl("grande|verde", names(df_input), ignore.case = TRUE)][1]
  col_fase1 <- names(df_input)[grepl("fase.*1|fase1", names(df_input), ignore.case = TRUE)][1]
  col_fase2 <- names(df_input)[grepl("fase.*2|fase2", names(df_input), ignore.case = TRUE)][1]
  col_bcrem <- names(df_input)[grepl("crema", names(df_input), ignore.case = TRUE)][1]
  col_bmad  <- names(df_input)[grepl("madur", names(df_input), ignore.case = TRUE)][1]
  col_bcos  <- names(df_input)[grepl("cosech", names(df_input), ignore.case = TRUE)][1]
  col_yem   <- names(df_input)[grepl("yema", names(df_input), ignore.case = TRUE)][1]
  
  col_prod  <- names(df_input)[grepl("plantas?.*prod", names(df_input), ignore.case = TRUE) & !grepl("no.*prod", names(df_input), ignore.case = TRUE)][1]
  col_noprod<- names(df_input)[grepl("plantas?.*no.*prod", names(df_input), ignore.case = TRUE)][1]
  col_mues  <- names(df_input)[grepl("muestra", names(df_input), ignore.case = TRUE)][1]
  col_obs   <- names(df_input)[grepl("observa", names(df_input), ignore.case = TRUE)][1]
  
  feval_raw <- if (!is.na(col_feval)) df_input[[col_feval]] else character(nrow(df_input))
  feval_d   <- extraer_solo_fecha(feval_raw)
  anio_num  <- suppressWarnings(as.numeric(format(feval_d, "%Y")))
  anio_num[is.na(anio_num)] <- 2026
  
  sem_num   <- suppressWarnings(as.integer(lubridate::isoweek(feval_d)))
  semana_txt <- paste0("Sem ", sem_num)
  
  dias_map  <- c("domingo", "lunes", "martes", "miércoles", "jueves", "viernes", "sábado")
  dia_idx   <- suppressWarnings(lubridate::wday(feval_d, week_start = 7))
  dia_txt   <- ifelse(is.na(dia_idx), "", dias_map[dia_idx])
  
  f_eval_str <- if (!is.na(col_feval)) as.character(df_input[[col_feval]]) else as.character(format(feval_d, "%d/%m/%Y"))
  f_reg_str  <- if (!is.na(col_freg)) as.character(df_input[[col_freg]]) else f_eval_str
  f_sub_str  <- if (!is.na(col_fsub)) as.character(df_input[[col_fsub]]) else f_eval_str
  
  dni_num   <- if (!is.na(col_dni)) suppressWarnings(as.numeric(gsub("\\D+", "", as.character(df_input[[col_dni]])))) else rep(NA_real_, nrow(df_input))
  nom_str   <- if (!is.na(col_nom)) trimws(as.character(df_input[[col_nom]])) else rep("", nrow(df_input))
  
  mod_raw   <- if (!is.na(col_mod)) df_input[[col_mod]] else rep("", nrow(df_input))
  tur_raw   <- if (!is.na(col_tur)) df_input[[col_tur]] else rep(1, nrow(df_input))
  mod_num   <- suppressWarnings(as.numeric(normalizar_modulo_acp(mod_raw, tur_raw, es_camp_2026 = TRUE)))
  tur_num   <- if (!is.na(col_tur)) suppressWarnings(as.numeric(df_input[[col_tur]])) else rep(NA_real_, nrow(df_input))
  val_num   <- if (!is.na(col_val)) suppressWarnings(as.numeric(df_input[[col_val]])) else rep(NA_real_, nrow(df_input))
  var_str   <- if (!is.na(col_var)) toupper(trimws(as.character(df_input[[col_var]]))) else rep("", nrow(df_input))
  pto_num   <- if (!is.na(col_pto)) suppressWarnings(as.numeric(df_input[[col_pto]])) else rep(1, nrow(df_input))
  
  eval_raw  <- if (!is.na(col_eval)) tolower(trimws(as.character(df_input[[col_eval]]))) else rep("", nrow(df_input))
  eval_str  <- dplyr::case_when(
    grepl("fases", eval_raw)  ~ "Conteo de Fases",
    grepl("flores", eval_raw) ~ "Conteo de Flores",
    TRUE ~ trimws(as.character(df_input[[col_eval]]))
  )
  
  num_val <- function(col_n) {
    if (!is.na(col_n) && col_n %in% names(df_input)) {
      v <- suppressWarnings(as.numeric(df_input[[col_n]]))
      v[is.na(v)] <- 0
      v
    } else {
      rep(0, nrow(df_input))
    }
  }
  
  v_bot   <- num_val(col_bot)
  v_flo   <- num_val(col_flo)
  v_bpeq  <- num_val(col_bpeq)
  v_bgra  <- num_val(col_bgra)
  v_fase1 <- num_val(col_fase1)
  v_fase2 <- num_val(col_fase2)
  v_bcrem <- num_val(col_bcrem)
  v_bmad  <- num_val(col_bmad)
  v_bcos  <- num_val(col_bcos)
  v_yem   <- num_val(col_yem)
  v_prod  <- num_val(col_prod)
  v_noprod<- num_val(col_noprod)
  v_mues  <- num_val(col_mues)
  
  v_obs   <- if (!is.na(col_obs)) as.character(df_input[[col_obs]]) else rep(NA_character_, nrow(df_input))
  
  # Nota ACP: TOTAL ORGANOS en la BD oficial suma exactamente 8 columnas (Botones Florales .. Bayas Maduras),
  # excluyendo Bayas Cosechables y Yemas Hinchadas.
  tot_organos <- v_bot + v_flo + v_bpeq + v_bgra + v_fase1 + v_fase2 + v_bcrem + v_bmad
  tot_plantas <- v_prod + v_noprod
  
  mflores_str <- dplyr::if_else(grepl("flores", eval_str, ignore.case = TRUE), as.character(v_mues), "0")
  mfases_str  <- dplyr::if_else(grepl("fases", eval_str, ignore.case = TRUE), as.character(v_mues), "0")
  
  concat_str  <- paste0(mod_num, tur_num, val_num, var_str)
  estado_str  <- "Cerrado"
  
  df_bd_mapped <- tibble(
    `Año`                   = anio_num,
    `Semana`                = semana_txt,
    `Dia`                   = dia_txt,
    `Fecha`                 = as.POSIXct(as.character(feval_d), tz = "UTC"),
    `Evaluación Fecha`      = f_reg_str,
    `Fecha Subida`          = f_sub_str,
    `DNI`                   = dni_num,
    `Nombres`               = nom_str,
    `Modulo`                = mod_num,
    `Turno`                 = tur_num,
    `Valvula`               = val_num,
    `VARIEDAD`              = var_str,
    `Punto`                 = pto_num,
    `Tipo de Evaluación`    = eval_str,
    `Botones Florales`      = v_bot,
    `Flores`                = v_flo,
    `Bayas Pequeñas`        = v_bpeq,
    `Bayas Grandes Verdes`  = v_bgra,
    `Fase 1`                = v_fase1,
    `Fase 2`                = v_fase2,
    `Bayas Cremas`          = v_bcrem,
    `Bayas Maduras`         = v_bmad,
    `Bayas Cosechables`     = v_bcos,
    `Yemas Hinchadas`       = v_yem,
    `Plantas Productivas`   = v_prod,
    `Plantas No Productivas`= v_noprod,
    `Muestra`               = v_mues,
    `Observación`           = v_obs,
    `TOTAL ORGANOS`         = tot_organos,
    `Total plantas`         = tot_plantas,
    `MFLORES`               = mflores_str,
    `MFASES`                = mfases_str,
    `CONCATENAR`            = concat_str,
    `ESTADO`                = estado_str
  )
  
  df_bd_mapped %>% filter(`Tipo de Evaluación` %in% c("Conteo de Flores", "Conteo de Fases"))
}

# Clave compuesta estandarizada para detectar registros nuevos vs existentes (funciona en esquema BD 34 cols y esquema normalizado)
generar_clave_conteo_bd <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(character(0))
  f_col <- if ("Fecha" %in% names(df)) {
    df$Fecha
  } else if ("Fecha de Evaluación" %in% names(df)) {
    df$`Fecha de Evaluación`
  } else {
    df[[1]]
  }
  f_str <- as.character(as.Date(extraer_solo_fecha(f_col)))
  
  norm_num_txt <- function(v) {
    v_num <- suppressWarnings(as.numeric(v))
    ifelse(!is.na(v_num), as.character(v_num), trimws(as.character(v)))
  }
  
  mod_v <- if ("Modulo" %in% names(df)) normalizar_modulo_acp(df$Modulo, if ("Turno" %in% names(df)) df$Turno else 1, es_camp_2026 = TRUE) else rep("", nrow(df))
  tur_v <- if ("Turno" %in% names(df)) norm_num_txt(df$Turno) else rep("", nrow(df))
  val_v <- if ("Valvula" %in% names(df)) norm_num_txt(df$Valvula) else rep("", nrow(df))
  var_v <- if ("VARIEDAD" %in% names(df)) {
    toupper(trimws(as.character(df$VARIEDAD)))
  } else if ("Variedad" %in% names(df)) {
    toupper(trimws(as.character(df$Variedad)))
  } else {
    rep("", nrow(df))
  }
  pto_v <- if ("Punto" %in% names(df)) norm_num_txt(df$Punto) else rep("", nrow(df))
  lab_v <- if ("Tipo de Evaluación" %in% names(df)) {
    df$`Tipo de Evaluación`
  } else if ("Evaluación" %in% names(df)) {
    df$Evaluación
  } else {
    rep("", nrow(df))
  }
  
  paste(f_str, trimws(as.character(mod_v)), tur_v, val_v, var_v, pto_v, toupper(trimws(as.character(lab_v))), sep = "___")
}

# Normaliza columna de timestamp ("Evaluación Fecha") a "YYYY-MM-DD HH:MM:SS" para huella única de envío móvil
normalizar_ts_registro_bd <- function(v) {
  if (is.null(v) || length(v) == 0) return(character(0))
  n <- length(v)
  out <- rep("", n)
  if (inherits(v, "POSIXt")) {
    ok <- !is.na(v)
    if (any(ok)) {
      s <- format(v[ok], "%Y-%m-%d %H:%M:%S")
      s[grepl("00:00:00$", s)] <- ""
      out[ok] <- s
    }
    return(out)
  }
  s_raw <- trimws(as.character(v))
  ok <- !is.na(s_raw) & nzchar(s_raw) & !(toupper(s_raw) %in% c("NA", "NAN", "NULL", "-"))
  if (!any(ok)) return(out)
  s_ok <- s_raw[ok]
  parsed <- suppressWarnings(lubridate::parse_date_time(
    s_ok,
    orders = c("dmy HMS", "ymd HMS", "dmy HM", "ymd HM"),
    tz = "UTC",
    quiet = TRUE
  ))
  has_p <- !is.na(parsed)
  res_ok <- rep("", length(s_ok))
  if (any(has_p)) {
    fmt <- format(parsed[has_p], "%Y-%m-%d %H:%M:%S")
    fmt[grepl("00:00:00$", fmt)] <- ""
    res_ok[has_p] <- fmt
  }
  out[ok] <- res_ok
  out
}

# Filtra un lote subido contra la base consolidada (RDS):
# Todo lo ya consolidado se asume correcto y se omite; devuelve solo filas nuevas/diferentes.
# Detecta coincidencia por:
#   1) Clave de ubicación/punto consolidada (Fecha + Módulo + Turno + Válvula + Variedad + Punto + Labor)
#   2) Huella de envío original (Evaluación Fecha + DNI + Labor [+ Punto si repetido en el mismo segundo]),
#      para omitir incluso filas cuya ubicación/variedad/fecha fue corregida en Fase 1 antes de consolidar.
filtrar_lote_contra_consolidado <- function(df_lote, df_hist_bd) {
  n_tot <- if (is.null(df_lote) || !is.data.frame(df_lote)) 0L else nrow(df_lote)
  if (n_tot == 0L) {
    return(list(df_diferentes = tibble(), n_total = 0L, n_omitidas = 0L, n_diferentes = 0L))
  }
  if (is.null(df_hist_bd) || !is.data.frame(df_hist_bd) || nrow(df_hist_bd) == 0L) {
    return(list(df_diferentes = df_lote, n_total = n_tot, n_omitidas = 0L, n_diferentes = n_tot))
  }
  
  # Recortar histórico a +/- 7 días alrededor de las fechas del lote para máxima velocidad
  f_lote <- as.Date(extraer_solo_fecha(if ("Fecha" %in% names(df_lote)) df_lote$Fecha else df_lote[[1]]))
  f_lote_ok <- f_lote[!is.na(f_lote)]
  df_h_sub <- df_hist_bd
  if (length(f_lote_ok) > 0 && "Fecha" %in% names(df_hist_bd)) {
    f_hist <- as.Date(extraer_solo_fecha(df_hist_bd$Fecha))
    f_min <- min(f_lote_ok) - 7L
    f_max <- max(f_lote_ok) + 7L
    keep_h <- which(!is.na(f_hist) & f_hist >= f_min & f_hist <= f_max)
    df_h_sub <- if (length(keep_h) > 0) df_hist_bd[keep_h, , drop = FALSE] else df_hist_bd[0, , drop = FALSE]
  }
  if (nrow(df_h_sub) == 0L) {
    return(list(df_diferentes = df_lote, n_total = n_tot, n_omitidas = 0L, n_diferentes = n_tot))
  }
  
  # 1. Coincidencia por clave consolidada (Fecha + Módulo + Turno + Válvula + Variedad + Punto + Labor)
  k1_lote <- generar_clave_conteo_bd(df_lote)
  k1_hist <- unique(generar_clave_conteo_bd(df_h_sub))
  match_k1 <- k1_lote %in% k1_hist
  
  # 2. Coincidencia por huella de envío móvil (Evaluación Fecha + DNI + Labor)
  extraer_huella_ts <- function(df) {
    col_ef <- intersect(c("Evaluación Fecha", "Fecha de Registro"), names(df))[1]
    col_dn <- intersect(c("DNI", "DNI Responsable"), names(df))[1]
    col_lb <- intersect(c("Tipo de Evaluación", "Evaluación"), names(df))[1]
    col_pt <- intersect(c("Punto"), names(df))[1]
    
    ts_v <- if (!is.na(col_ef)) normalizar_ts_registro_bd(df[[col_ef]]) else rep("", nrow(df))
    dn_v <- if (!is.na(col_dn)) {
      d_num <- suppressWarnings(as.numeric(df[[col_dn]]))
      ifelse(!is.na(d_num), as.character(as.integer(d_num)), trimws(as.character(df[[col_dn]])))
    } else rep("", nrow(df))
    lb_v <- if (!is.na(col_lb)) toupper(trimws(as.character(df[[col_lb]]))) else rep("", nrow(df))
    pt_v <- if (!is.na(col_pt)) as.character(suppressWarnings(as.integer(df[[col_pt]]))) else rep("", nrow(df))
    pt_v[is.na(pt_v)] <- ""
    
    valido <- nzchar(ts_v) & nzchar(dn_v) & nzchar(lb_v)
    base_k <- ifelse(valido, paste(ts_v, dn_v, lb_v, sep = "___"), "")
    pto_k  <- ifelse(valido, paste(ts_v, dn_v, lb_v, pt_v, sep = "___"), "")
    list(base = base_k, pto = pto_k)
  }
  
  h_lote <- extraer_huella_ts(df_lote)
  h_hist <- extraer_huella_ts(df_h_sub)
  hist_base_set <- unique(h_hist$base[nzchar(h_hist$base)])
  hist_pto_set  <- unique(h_hist$pto[nzchar(h_hist$pto)])
  
  # Si una misma huella (ts + DNI + labor) aparece más de una vez en el lote, desambiguar por Punto
  tab_base <- table(h_lote$base[nzchar(h_lote$base)])
  dup_base <- names(tab_base[tab_base > 1L])
  
  match_k2 <- ifelse(
    !nzchar(h_lote$base),
    FALSE,
    ifelse(
      h_lote$base %in% dup_base,
      h_lote$pto %in% hist_pto_set,
      h_lote$base %in% hist_base_set
    )
  )
  
  ya_consolidado <- match_k1 | match_k2
  df_dif <- df_lote[!ya_consolidado, , drop = FALSE]
  
  list(
    df_diferentes = df_dif,
    n_total       = n_tot,
    n_omitidas    = as.integer(sum(ya_consolidado)),
    n_diferentes  = as.integer(nrow(df_dif))
  )
}

# Alinear tipos y columnas de un lote mapeado al esquema exacto de 34 columnas del espejo RDS BD
alinear_esquema_bd <- function(df_lote, df_plantilla) {
  if (is.null(df_lote) || nrow(df_lote) == 0) return(df_lote)
  if (is.null(df_plantilla) || nrow(df_plantilla) == 0) return(df_lote)
  
  cols_target <- names(df_plantilla)
  out <- tibble::tibble(.rows = nrow(df_lote))
  
  for (col in cols_target) {
    tpl <- df_plantilla[[col]]
    val <- if (col %in% names(df_lote)) df_lote[[col]] else rep(NA, nrow(df_lote))
    
    if (inherits(tpl, "POSIXt")) {
      out[[col]] <- as.POSIXct(as.character(extraer_solo_fecha(val)), tz = "UTC")
    } else if (inherits(tpl, "Date")) {
      out[[col]] <- as.Date(extraer_solo_fecha(val))
    } else if (is.numeric(tpl)) {
      out[[col]] <- suppressWarnings(as.numeric(val))
    } else {
      out[[col]] <- as.character(val)
    }
  }
  out
}

# 3. Analizar filas nuevas vs existentes (duplicadas) con clave compuesta contra el espejo RDS
analizar_conteo_para_consolidar <- function(df_mapped, df_hist = NULL) {
  if (is.null(df_mapped) || nrow(df_mapped) == 0) {
    return(list(
      total_filas      = 0,
      n_nuevas         = 0,
      n_duplicadas     = 0,
      filas_nuevas     = tibble(),
      filas_existentes = tibble(),
      fechas           = character(0),
      semanas          = character(0),
      modulos          = character(0)
    ))
  }
  
  if (is.null(df_hist) || nrow(df_hist) == 0) {
    df_hist <- tryCatch(cargar_bd_espejo_rds(forzar_descarga = FALSE), error = function(e) NULL)
  }
  
  f_str <- as.character(as.Date(extraer_solo_fecha(df_mapped$Fecha)))
  keys_new <- generar_clave_conteo_bd(df_mapped)
  
  keys_hist_set <- character(0)
  if (!is.null(df_hist) && nrow(df_hist) > 0) {
    keys_hist <- generar_clave_conteo_bd(df_hist)
    keys_hist_set <- unique(keys_hist[!is.na(keys_hist) & nzchar(keys_hist)])
  }
  
  es_duplicado     <- keys_new %in% keys_hist_set
  df_nuevas        <- df_mapped[!es_duplicado, , drop = FALSE]
  df_existentes    <- df_mapped[es_duplicado, , drop = FALSE]
  
  list(
    total_filas      = nrow(df_mapped),
    n_nuevas         = nrow(df_nuevas),
    n_duplicadas     = sum(es_duplicado),
    filas_nuevas     = df_nuevas,
    filas_existentes = df_existentes,
    fechas           = sort(unique(na.omit(f_str))),
    semanas          = sort(unique(na.omit(df_mapped$Semana))),
    modulos          = sort(unique(na.omit(df_mapped$Modulo)))
  )
}

# 4. Consolidar instantáneamente en el RDS espejo (SIN tocar el Excel aún - < 1s)
#    modo_duplicados = "omitir" (anexa solo nuevas) | "reemplazar" (anexa nuevas + reemplaza existentes en su posición)
consolidar_en_rds_espejo <- function(df_mapped, modo_duplicados = c("omitir", "reemplazar"), access_token = NULL) {
  modo_duplicados <- match.arg(modo_duplicados)
  if (is.null(df_mapped) || nrow(df_mapped) == 0) {
    return(list(success = FALSE, message = "No hay registros válidos para consolidar.", n_agregadas = 0, n_reemplazadas = 0, n_omitidas = 0))
  }
  
  df_bd <- cargar_bd_espejo_rds(forzar_descarga = FALSE, access_token = access_token)
  if (is.null(df_bd) || nrow(df_bd) == 0) {
    df_bd <- df_mapped
    guardar_rds_espejo(df_bd, access_token = access_token, subir_drive_api = TRUE)
    return(list(
      success            = TRUE,
      n_agregadas        = nrow(df_mapped),
      n_reemplazadas     = 0L,
      n_omitidas         = 0L,
      total_acumulado    = nrow(df_bd),
      df_bd_actualizado  = df_bd,
      df_std_actualizado = normalizar_conteo_bd(df_bd),
      ruta_rds           = RUTA_CONTEO_RDS_LOCAL
    ))
  }
  
  df_lote <- alinear_esquema_bd(df_mapped, df_bd)
  keys_bd   <- generar_clave_conteo_bd(df_bd)
  keys_lote <- generar_clave_conteo_bd(df_lote)
  
  # Quedarnos con la última ocurrencia por clave dentro del mismo lote si se repite
  if (any(duplicated(keys_lote))) {
    idx_ult <- !duplicated(keys_lote, fromLast = TRUE)
    df_lote   <- df_lote[idx_ult, , drop = FALSE]
    keys_lote <- keys_lote[idx_ult]
  }
  
  pos_match <- match(keys_lote, keys_bd)
  es_nueva  <- is.na(pos_match)
  
  df_nuevas     <- df_lote[es_nueva, , drop = FALSE]
  df_existentes <- df_lote[!es_nueva, , drop = FALSE]
  pos_exist     <- pos_match[!es_nueva]
  
  n_reemplazadas <- 0L
  n_omitidas     <- nrow(df_existentes)
  
  if (modo_duplicados == "reemplazar" && nrow(df_existentes) > 0) {
    df_bd[pos_exist, ] <- df_existentes
    n_reemplazadas <- nrow(df_existentes)
    n_omitidas     <- 0L
  }
  
  if (nrow(df_nuevas) > 0) {
    df_bd <- bind_rows(df_bd, df_nuevas)
  }
  
  if (nrow(df_nuevas) > 0 || n_reemplazadas > 0) {
    guardar_rds_espejo(df_bd, access_token = access_token, subir_drive_api = TRUE)
  }
  
  list(
    success            = TRUE,
    n_agregadas        = nrow(df_nuevas),
    n_reemplazadas     = n_reemplazadas,
    n_omitidas         = n_omitidas,
    total_acumulado    = nrow(df_bd),
    df_bd_actualizado  = df_bd,
    df_std_actualizado = normalizar_conteo_bd(df_bd),
    ruta_rds           = RUTA_CONTEO_RDS_LOCAL
  )
}

# Compatibilidad con llamadas previas
actualizar_cache_rds_con_nuevas_filas <- function(df_nuevas, ruta_rds = RUTA_CONTEO_RDS_LOCAL, access_token = NULL) {
  if (is.null(df_nuevas) || nrow(df_nuevas) == 0) return(invisible(NULL))
  res <- consolidar_en_rds_espejo(df_nuevas, modo_duplicados = "omitir", access_token = access_token)
  invisible(res$df_bd_actualizado)
}

# 5. PASO FINAL: Volcar nuevas filas y/o reemplazar existentes en el Excel destino (TEST o PRODUCCIÓN)
#    y mantener sincronizado el espejo RDS.
#    - En local con Unidad G:: opera sobre copia temporal local y sobrescribe en G:
#    - En shinyapps.io (sin G:) con login Google @acpagro.com: descarga el Excel desde Drive,
#      aplica cambios en hoja BD y sube tanto el .xlsx como el .rds espejo directo a Google Drive vía API v3.
volcar_cambios_a_excel_final <- function(df_lote,
                                         modo_duplicados = c("omitir", "reemplazar"),
                                         ruta_destino = RUTA_CONTEO_EXCEL_ACTIVO,
                                         access_token = NULL) {
  modo_duplicados <- match.arg(modo_duplicados)
  if (is.null(df_lote) || nrow(df_lote) == 0) {
    return(list(success = FALSE, message = "No hay registros pendientes para volcar al Excel.", n_agregadas = 0, n_reemplazadas = 0))
  }
  
  tiene_drive_g <- dir.exists(DIR_CONTEO_DRIVE_G)
  tiene_token   <- !is.null(access_token) && is.character(access_token) && nzchar(trimws(access_token))
  usar_api_nube <- !tiene_drive_g && tiene_token && nzchar(ID_DRIVE_EXCEL_ACTIVO)
  
  # Si estamos en la nube SIN token Google, solo actualizamos el RDS local de sesión y avisamos
  if (!tiene_drive_g && !usar_api_nube) {
    res_rds <- consolidar_en_rds_espejo(df_lote, modo_duplicados = modo_duplicados, access_token = access_token)
    return(list(
      success            = TRUE,
      modo_nube          = TRUE,
      subido_a_drive     = FALSE,
      entorno            = ETIQUETA_ENTORNO_CONTEO,
      n_agregadas        = res_rds$n_agregadas,
      n_reemplazadas     = res_rds$n_reemplazadas,
      n_omitidas         = res_rds$n_omitidas,
      total_acumulado    = res_rds$total_acumulado,
      df_bd_actualizado  = res_rds$df_bd_actualizado,
      df_std_actualizado = res_rds$df_std_actualizado,
      ruta               = RUTA_CONTEO_RDS_LOCAL,
      message            = sprintf("Sesión Google no activa para escritura en Drive. Inicia sesión con tu correo @%s o descarga el Excel consolidado.", GOOGLE_DOMINIO_PERMITIDO)
    ))
  }
  
  # Preparar copia temporal local del libro Excel destino
  tmp_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp_xlsx), add = TRUE)
  
  if (tiene_drive_g) {
    if (!ES_ENTORNO_PROD) {
      asegurar_archivo_conteo_test(origen = RUTA_CONTEO_HISTORICO_EXCEL, destino = ruta_destino)
    } else if (!file.exists(ruta_destino)) {
      stop(paste("No se encontró el archivo Excel de PRODUCCIÓN:", ruta_destino))
    }
    if (!file.copy(ruta_destino, tmp_xlsx, overwrite = TRUE)) {
      stop(paste("No se pudo copiar el libro destino a temporal local:", ruta_destino))
    }
  } else {
    # Entorno nube (shinyapps.io) autenticado: descargar Excel destino directamente desde Google Drive
    ok_dl_xl <- descargar_archivo_drive_autenticado(
      id_archivo   = ID_DRIVE_EXCEL_ACTIVO,
      destino      = tmp_xlsx,
      access_token = access_token,
      min_bytes    = 50000
    )
    if (!isTRUE(ok_dl_xl)) {
      stop(sprintf("No se pudo descargar %s desde Google Drive (ID: %s). Verifica tu sesión @%s.", NOMBRE_EXCEL_ACTIVO, ID_DRIVE_EXCEL_ACTIVO, GOOGLE_DOMINIO_PERMITIDO))
    }
  }
  
  # Leer hoja BD actual del Excel para localizar claves exactas y números de fila reales
  df_excel_actual <- leer_hoja_bd_desde_excel(tmp_xlsx)
  df_lote_aligned <- alinear_esquema_bd(df_lote, df_excel_actual)
  
  keys_excel <- generar_clave_conteo_bd(df_excel_actual)
  keys_lote  <- generar_clave_conteo_bd(df_lote_aligned)
  
  if (any(duplicated(keys_lote))) {
    idx_ult <- !duplicated(keys_lote, fromLast = TRUE)
    df_lote_aligned <- df_lote_aligned[idx_ult, , drop = FALSE]
    keys_lote       <- keys_lote[idx_ult]
  }
  
  pos_match     <- match(keys_lote, keys_excel)
  es_nueva      <- is.na(pos_match)
  df_nuevas_xl  <- df_lote_aligned[es_nueva, , drop = FALSE]
  df_exist_xl   <- df_lote_aligned[!es_nueva, , drop = FALSE]
  filas_xl_repl <- pos_match[!es_nueva] + 1L  # +1 por la fila de encabezados en Excel
  
  n_agregadas_xl    <- nrow(df_nuevas_xl)
  n_reemplazadas_xl <- if (modo_duplicados == "reemplazar") nrow(df_exist_xl) else 0L
  
  if (n_agregadas_xl == 0L && n_reemplazadas_xl == 0L) {
    guardar_rds_espejo(df_excel_actual, access_token = access_token, subir_drive_api = usar_api_nube)
    return(list(
      success            = TRUE,
      modo_nube          = !tiene_drive_g,
      subido_a_drive     = FALSE,
      sin_cambios_excel  = TRUE,
      entorno            = ETIQUETA_ENTORNO_CONTEO,
      n_agregadas        = 0L,
      n_reemplazadas     = 0L,
      n_omitidas         = nrow(df_exist_xl),
      total_acumulado    = nrow(df_excel_actual),
      df_bd_actualizado  = df_excel_actual,
      df_std_actualizado = normalizar_conteo_bd(df_excel_actual),
      ruta               = if (tiene_drive_g) ruta_destino else paste0("Drive ID: ", ID_DRIVE_EXCEL_ACTIVO),
      message            = sprintf("El Excel %s ya contenía todos los registros (0 filas nuevas y reemplazo desactivado).", NOMBRE_EXCEL_ACTIVO)
    ))
  }
  
  wb <- openxlsx::loadWorkbook(tmp_xlsx)
  ws_idx <- which(wb$sheet_names == "BD")
  if (length(ws_idx) == 0) {
    stop("La hoja 'BD' no existe en el libro destino.")
  }
  
  # Reemplazar filas existentes en su posición original si el usuario lo solicitó
  if (n_reemplazadas_xl > 0L) {
    for (i in seq_len(n_reemplazadas_xl)) {
      openxlsx::writeData(
        wb,
        sheet    = "BD",
        x        = df_exist_xl[i, , drop = FALSE],
        startRow = filas_xl_repl[i],
        colNames = FALSE
      )
    }
  }
  
  # Anexar nuevas filas al final de la hoja BD
  max_r   <- max(wb$worksheets[[ws_idx]]$sheet_data$rows)
  start_r <- max_r + 1L
  if (n_agregadas_xl > 0L) {
    openxlsx::writeData(
      wb,
      sheet    = "BD",
      x        = df_nuevas_xl,
      startRow = start_r,
      colNames = FALSE
    )
  }
  
  openxlsx::saveWorkbook(wb, tmp_xlsx, overwrite = TRUE)
  
  # Persistir Excel destino: en local sobre G:, en nube vía Google Drive REST API v3
  if (tiene_drive_g) {
    if (!file.copy(tmp_xlsx, ruta_destino, overwrite = TRUE)) {
      stop(paste("No se pudo sobrescribir el libro destino en Red G: (¿está abierto en Excel?):", ruta_destino))
    }
  } else {
    res_up_xl <- subir_archivo_drive_autenticado(
      id_archivo   = ID_DRIVE_EXCEL_ACTIVO,
      ruta_local   = tmp_xlsx,
      access_token = access_token,
      mime_type    = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
    )
    if (!isTRUE(res_up_xl$success)) {
      stop(res_up_xl$message)
    }
  }
  
  # Asegurar espejo RDS 100% idéntico al Excel recién guardado (local + Drive G: o Drive API v3)
  df_bd_final <- df_excel_actual
  if (n_reemplazadas_xl > 0L) {
    df_bd_final[pos_match[!es_nueva], ] <- df_exist_xl
  }
  if (n_agregadas_xl > 0L) {
    df_bd_final <- bind_rows(df_bd_final, df_nuevas_xl)
  }
  guardar_rds_espejo(df_bd_final, access_token = access_token, subir_drive_api = usar_api_nube)
  
  list(
    success            = TRUE,
    modo_nube          = !tiene_drive_g,
    subido_a_drive     = usar_api_nube,
    sin_cambios_excel  = FALSE,
    entorno            = ETIQUETA_ENTORNO_CONTEO,
    n_agregadas        = n_agregadas_xl,
    n_reemplazadas     = n_reemplazadas_xl,
    n_omitidas         = if (modo_duplicados == "omitir") nrow(df_exist_xl) else 0L,
    fila_inicio        = start_r,
    fila_fin           = start_r + max(0L, n_agregadas_xl - 1L),
    total_acumulado    = nrow(df_bd_final),
    df_bd_actualizado  = df_bd_final,
    df_std_actualizado = normalizar_conteo_bd(df_bd_final),
    ruta               = if (tiene_drive_g) ruta_destino else paste0("Google Drive (", NOMBRE_EXCEL_ACTIVO, ")")
  )
}

# Wrapper de compatibilidad
ejecutar_consolidacion_bd_test <- function(df_nuevas, ruta_destino = RUTA_CONTEO_EXCEL_ACTIVO, modo_duplicados = "omitir", access_token = NULL) {
  volcar_cambios_a_excel_final(df_lote = df_nuevas, modo_duplicados = modo_duplicados, ruta_destino = ruta_destino, access_token = access_token)
}

# ==============================================================================
# AUDITORÍA DETALLADA: CONTEO (FLORES) Y FASES POR SEPARADO
# ==============================================================================

# 1. Identificar registros duplicados con Matriz de 4 Casos ACP
identificar_duplicados_evaluacion <- function(df, tipo_eval = NULL, prog = NULL) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  
  col_lab <- names(df)[grepl("^tipo.*eval|^evalua", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
  if (!is.null(tipo_eval) && !is.na(col_lab)) {
    df <- df[grepl(tipo_eval, df[[col_lab]], ignore.case = TRUE), , drop = FALSE]
  }
  if (nrow(df) == 0) return(tibble())
  
  col_feval <- if ("Fecha" %in% names(df)) "Fecha" else names(df)[grepl("^fecha", names(df), ignore.case = TRUE)][1]
  col_mod   <- names(df)[grepl("^modul", names(df), ignore.case = TRUE)][1]
  col_tur   <- names(df)[grepl("^turno", names(df), ignore.case = TRUE)][1]
  col_val   <- names(df)[grepl("^valv", names(df), ignore.case = TRUE)][1]
  col_pto   <- names(df)[grepl("^punto", names(df), ignore.case = TRUE)][1]
  col_dni   <- names(df)[grepl("^dni", names(df), ignore.case = TRUE)][1]
  
  f_str <- as.character(as.Date(extraer_solo_fecha(df[[col_feval]])))
  dni_str <- as.character(as.integer(suppressWarnings(as.numeric(df[[col_dni]]))))
  
  es_flores <- if (!is.null(tipo_eval)) grepl("flores", tipo_eval, ignore.case = TRUE) else FALSE
  cols_organos <- if (es_flores) {
    c("Botones Florales", "Flores", "Bayas Pequeñas", "Bayas Grandes Verdes")
  } else {
    c("Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras", "Bayas Cosechables", "Yemas Hinchadas")
  }
  cols_presentes <- intersect(cols_organos, names(df))
  
  df_temp <- df %>%
    mutate(
      .f_clean = f_str,
      .mod_clean = as.character(.data[[col_mod]]),
      .tur_clean = as.character(.data[[col_tur]]),
      .val_clean = as.character(.data[[col_val]]),
      .pto_clean = as.character(.data[[col_pto]]),
      .dni_clean = dni_str,
      .data_fp = if (length(cols_presentes) > 0) apply(across(all_of(cols_presentes)), 1, function(r) paste(r, collapse = "_")) else as.character(row_number())
    )
  
  dups <- df_temp %>%
    group_by(.f_clean, .mod_clean, .tur_clean, .val_clean, .pto_clean) %>%
    filter(n() > 1) %>%
    mutate(
      `Repeticiones` = n(),
      .n_dnis = n_distinct(.dni_clean),
      .n_fps  = n_distinct(.data_fp),
      `Dictamen Duplicidad` = case_when(
        .n_dnis == 1 & .n_fps == 1 ~ "Se elimina (Mismo evaluador - mismos datos)",
        .n_dnis == 1 & .n_fps > 1  ~ "Se observa (Mismo evaluador - diferentes datos)",
        .n_dnis > 1  & .n_fps > 1  ~ "Se observa (Diferentes evaluador - diferentes datos)",
        .n_dnis > 1  & .n_fps == 1 ~ "Se observa y se reporta evaluador no programado (Mismos datos - diferente evaluador)",
        TRUE ~ "Se observa"
      ),
      `Acción Requerida` = case_when(
        grepl("Se elimina", `Dictamen Duplicidad`) ~ "Eliminar reenvío idéntico",
        grepl("reporta evaluador no programado", `Dictamen Duplicidad`) ~ "Reportar evaluador no programado",
        TRUE ~ "Auditar registros divergentes en campo"
      ),
      `Severidad` = case_when(
        grepl("Se elimina", `Dictamen Duplicidad`) ~ "Baja",
        grepl("reporta evaluador no programado", `Dictamen Duplicidad`) ~ "Crítica",
        TRUE ~ "Alta"
      )
    ) %>%
    ungroup() %>%
    arrange(desc(`Repeticiones`), .f_clean, .mod_clean, .tur_clean, .val_clean, .pto_clean) %>%
    select(-starts_with(".f_clean"), -starts_with(".mod_clean"), -starts_with(".tur_clean"),
           -starts_with(".val_clean"), -starts_with(".pto_clean"), -starts_with(".dni_clean"),
           -starts_with(".data_fp"), -starts_with(".n_dnis"), -starts_with(".n_fps"))
  
  dups
}

# Helper interno: calcula Total Órganos consistente con fórmula oficial ACP:
# - Órganos Florales (Conteo de Flores): Botones Florales + Flores
# - Órganos Fases (Conteo de Fases / general): Botones Florales + Flores + Bayas Pequeñas +
#   Bayas Grandes Verdes + Fase 1 + Fase 2 + Bayas Cremas + Bayas Maduras (excluye Cosechables y Yemas)
calcular_total_organos_bd <- function(df, tipo_eval = NULL) {
  if (is.null(df) || nrow(df) == 0) return(numeric(0))
  nms <- names(df)
  
  sumar_patrones <- function(pats) {
    cols_enc <- unique(na.omit(vapply(pats, function(pat) {
      m <- nms[grepl(pat, nms, ignore.case = TRUE)]
      if (length(m) > 0) m[1] else NA_character_
    }, character(1))))
    if (length(cols_enc) == 0) return(NULL)
    tot <- numeric(nrow(df))
    for (cn in cols_enc) {
      v <- suppressWarnings(as.numeric(df[[cn]]))
      v[is.na(v)] <- 0
      tot <- tot + v
    }
    tot
  }
  
  pats_flores <- c("boton", "^flor(es)?$")
  pats_fases  <- c("boton", "^flor(es)?$", "peque", "grande|verde", "fase.*1|fase1", "fase.*2|fase2", "crema", "madur")
  
  if (!is.null(tipo_eval) && grepl("flores", tipo_eval, ignore.case = TRUE)) {
    res <- sumar_patrones(pats_flores)
    if (!is.null(res)) return(res)
  } else if (!is.null(tipo_eval) && grepl("fases", tipo_eval, ignore.case = TRUE)) {
    res <- sumar_patrones(pats_fases)
    if (!is.null(res)) return(res)
  } else {
    # Mezcla de Flores y Fases: aplicar fórmula específica por fila según Tipo de Evaluación
    col_lab <- nms[grepl("^tipo.*eval|^evalua", nms, ignore.case = TRUE) & !grepl("fecha", nms, ignore.case = TRUE)][1]
    res_fl <- sumar_patrones(pats_flores)
    res_fa <- sumar_patrones(pats_fases)
    if (!is.na(col_lab) && !is.null(res_fl) && !is.null(res_fa)) {
      es_fl_row <- grepl("flores", as.character(df[[col_lab]]), ignore.case = TRUE)
      return(ifelse(es_fl_row, res_fl, res_fa))
    }
    if (!is.null(res_fa)) return(res_fa)
  }
  
  col_tot <- nms[grepl("^total.*organ", nms, ignore.case = TRUE)][1]
  if (!is.na(col_tot)) {
    v <- suppressWarnings(as.numeric(df[[col_tot]]))
    v[is.na(v)] <- 0
    return(v)
  }
  rep(0, nrow(df))
}

# Helper interno: extrae número de muestras por fila (Muestra, o MFLORES/MFASES como respaldo)
extraer_muestra_bd <- function(df, tipo_eval = NULL) {
  if (is.null(df) || nrow(df) == 0) return(numeric(0))
  nms <- names(df)
  
  col_mues <- nms[grepl("^muestra$", nms, ignore.case = TRUE)][1]
  m_val <- if (!is.na(col_mues)) suppressWarnings(as.numeric(df[[col_mues]])) else rep(NA_real_, nrow(df))
  
  col_mfl <- nms[grepl("^mflores$", nms, ignore.case = TRUE)][1]
  col_mfa <- nms[grepl("^mfases$", nms, ignore.case = TRUE)][1]
  col_lab <- nms[grepl("^tipo.*eval|^evalua", nms, ignore.case = TRUE) & !grepl("fecha", nms, ignore.case = TRUE)][1]
  
  es_fl <- if (!is.null(tipo_eval)) {
    rep(grepl("flores", tipo_eval, ignore.case = TRUE), nrow(df))
  } else if (!is.na(col_lab)) {
    grepl("flores", as.character(df[[col_lab]]), ignore.case = TRUE)
  } else {
    rep(FALSE, nrow(df))
  }
  
  m_fl <- if (!is.na(col_mfl)) suppressWarnings(as.numeric(df[[col_mfl]])) else rep(NA_real_, nrow(df))
  m_fa <- if (!is.na(col_mfa)) suppressWarnings(as.numeric(df[[col_mfa]])) else rep(NA_real_, nrow(df))
  m_alt <- ifelse(es_fl, m_fl, m_fa)
  
  out <- ifelse(!is.na(m_val) & m_val > 0, m_val, ifelse(!is.na(m_alt) & m_alt > 0, m_alt, NA_real_))
  out
}

# Quita de la programación las filas de conteo cuya "variedad" es un marcador del Excel
# (MUERTAS = plantas muertas, VACIA = válvula sin plantas): no son evaluables y generaban faltantes falsos.
filtrar_programacion_evaluable <- function(df_p) {
  if (is.null(df_p) || !is.data.frame(df_p) || nrow(df_p) == 0) return(df_p)
  if (all(c("Modulo", "Turno") %in% names(df_p))) {
    df_p$Modulo <- normalizar_modulo_acp(df_p$Modulo, df_p$Turno)
  }
  if (!("Variedad" %in% names(df_p))) return(df_p)
  var_n <- toupper(trimws(as.character(df_p$Variedad)))
  es_marcador <- !is.na(var_n) & grepl("^(MUERTAS?|VAC[IÍ]AS?)$", var_n)
  es_conteo <- if ("Labor" %in% names(df_p)) as.character(df_p$Labor) %in% c("Conteo de Flores", "Conteo de Fases") else TRUE
  df_p[!(es_marcador & es_conteo), , drop = FALSE]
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

# Helper interno: extrae clave (Año, Semana) y claves normalizadas de Módulo/Turno/Válvula
extraer_claves_semana_valvula <- function(df) {
  nms <- names(df)
  col_feval <- if ("Fecha" %in% nms) "Fecha" else if ("Fecha de Evaluación" %in% nms) "Fecha de Evaluación" else nms[grepl("^fecha", nms, ignore.case = TRUE)][1]
  col_sem   <- if ("Semana_Num" %in% nms) "Semana_Num" else if ("Semana" %in% nms) "Semana" else NA_character_
  col_anio  <- if ("Año" %in% nms) "Año" else if ("Anio" %in% nms) "Anio" else NA_character_
  col_mod   <- nms[grepl("^modul", nms, ignore.case = TRUE)][1]
  col_tur   <- nms[grepl("^turno", nms, ignore.case = TRUE)][1]
  col_val   <- nms[grepl("^valv", nms, ignore.case = TRUE)][1]
  col_pto   <- nms[grepl("^punto", nms, ignore.case = TRUE)][1]
  
  fec_d <- if (!is.na(col_feval)) extraer_solo_fecha(df[[col_feval]]) else rep(as.Date(NA), nrow(df))
  sem_n <- if (!is.na(col_sem)) {
    suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(df[[col_sem]]))))
  } else {
    rep(NA_integer_, nrow(df))
  }
  sem_n <- ifelse(is.na(sem_n) & !is.na(fec_d), as.integer(lubridate::isoweek(fec_d)), sem_n)
  
  anio_n <- if (!is.na(col_anio)) {
    suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(df[[col_anio]]))))
  } else {
    rep(NA_integer_, nrow(df))
  }
  anio_n <- ifelse(is.na(anio_n) & !is.na(fec_d), as.integer(lubridate::isoyear(fec_d)), anio_n)
  anio_n <- ifelse(is.na(anio_n), as.integer(format(Sys.Date(), "%Y")), anio_n)
  
  tur_vec <- if (!is.na(col_tur)) suppressWarnings(as.numeric(df[[col_tur]])) else rep(NA_real_, nrow(df))
  mod_raw <- if (!is.na(col_mod)) sub("\\.0+$", "", trimws(as.character(df[[col_mod]]))) else rep("", nrow(df))
  mod_std <- if (!is.na(col_mod)) sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(mod_raw, tur_vec, es_camp_2026 = TRUE)))) else mod_raw
  
  list(
    fec_d  = fec_d,
    anio_k = anio_n,
    sem_k  = sem_n,
    mod_k  = mod_std,
    tur_k  = tur_vec,
    val_k  = if (!is.na(col_val)) suppressWarnings(as.numeric(df[[col_val]])) else rep(NA_real_, nrow(df)),
    pto_k  = if (!is.na(col_pto)) suppressWarnings(as.integer(df[[col_pto]])) else rep(NA_integer_, nrow(df))
  )
}

# ==============================================================================
# MOTOR DE DISPERSIÓN ENTRE MUESTRAS — CAMPAÑA 2026 (Baseline Empírico CV + SD)
# Reemplaza la regla fija P1 vs P2 por percentiles robustos (P85 / P90 / P95)
# calculados por (Estadio × Tamaño de Muestra) sobre la Campaña 2026.
# ==============================================================================
.CACHE_BASELINE_DISP_2026 <- new.env(parent = emptyenv())

obtener_cols_estadios_2026 <- function(df, es_flores = FALSE) {
  cands <- if (isTRUE(es_flores)) {
    c("Botones Florales", "Flores", "Yemas Hinchadas")
  } else {
    c("Bayas Pequeñas", "Bayas Grandes Verdes", "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras")
  }
  intersect(cands, names(df))
}

calcular_baseline_dispersion_2026 <- function(df_hist, es_flores = FALSE) {
  if (is.null(df_hist) || !is.data.frame(df_hist) || nrow(df_hist) == 0) return(NULL)
  
  lab_key <- if (isTRUE(es_flores)) "flores" else "fases"
  lab_tipo_str <- if (isTRUE(es_flores)) "Flores" else "Fases"
  col_lab_h <- names(df_hist)[grepl("^tipo.*eval|^evalua", names(df_hist), ignore.case = TRUE) & !grepl("fecha", names(df_hist), ignore.case = TRUE)][1]
  sub_h <- if (!is.na(col_lab_h)) df_hist[grepl(lab_key, df_hist[[col_lab_h]], ignore.case = TRUE), , drop = FALSE] else df_hist
  if (nrow(sub_h) < 10) return(NULL)
  
  cols_est <- obtener_cols_estadios_2026(sub_h, es_flores = es_flores)
  if (length(cols_est) == 0) return(NULL)
  
  cl_h <- extraer_claves_semana_valvula(sub_h)
  sems_ok <- cl_h$sem_k[!is.na(cl_h$sem_k)]
  cache_key <- paste(
    lab_key,
    nrow(sub_h),
    if (length(sems_ok) > 0) min(sems_ok) else 0L,
    if (length(sems_ok) > 0) max(sems_ok) else 0L,
    sep = "|"
  )
  if (exists(cache_key, envir = .CACHE_BASELINE_DISP_2026, inherits = FALSE)) {
    return(get(cache_key, envir = .CACHE_BASELINE_DISP_2026, inherits = FALSE))
  }
  
  mues_h <- extraer_muestra_bd(sub_h, tipo_eval = lab_tipo_str)
  base_h <- tibble(
    .anio_k   = cl_h$anio_k,
    .sem_k    = cl_h$sem_k,
    .mod_k    = cl_h$mod_k,
    .tur_k    = cl_h$tur_k,
    .val_k    = cl_h$val_k,
    .pto_num  = cl_h$pto_k,
    .mues     = mues_h,
    .mues_grp = ifelse(!is.na(mues_h) & mues_h > 0, as.integer(round(mues_h)), 0L)
  )
  for (ce in cols_est) {
    v_raw <- suppressWarnings(as.numeric(sub_h[[ce]]))
    base_h[[ce]] <- ifelse(!is.na(mues_h) & mues_h > 0, v_raw / mues_h, v_raw)
  }
  
  base_h <- base_h %>%
    filter(!is.na(.sem_k), nzchar(.mod_k), !is.na(.tur_k), !is.na(.val_k), !is.na(.pto_num), .pto_num >= 1L) %>%
    distinct(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, .pto_num, .keep_all = TRUE)
  
  if (nrow(base_h) < 10) return(NULL)
  
  min_media_ref <- if (isTRUE(es_flores)) 1.0 else 2.0
  
  long_h <- base_h %>%
    pivot_longer(
      cols = all_of(cols_est),
      names_to = ".estadio",
      values_to = ".val_pl",
      values_drop_na = TRUE
    )
  
  disp_h <- long_h %>%
    group_by(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, .estadio, .mues_grp) %>%
    summarise(
      .n_ptos = n(),
      .media  = mean(.val_pl, na.rm = TRUE),
      .sd_v   = sd(.val_pl, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(.n_ptos >= 2L, is.finite(.sd_v), is.finite(.media), .media >= min_media_ref) %>%
    mutate(.cv_v = 100 * .sd_v / .media)
  
  if (nrow(disp_h) < 10) return(NULL)
  
  q_safe <- function(x, p) as.numeric(stats::quantile(x, probs = p, na.rm = TRUE, names = FALSE, type = 7))
  
  ref_est_mues <- disp_h %>%
    group_by(.estadio, .mues_grp) %>%
    summarise(
      .n_ref   = n(),
      .cv_p50  = q_safe(.cv_v, 0.50),
      .cv_p85  = q_safe(.cv_v, 0.85),
      .cv_p90  = q_safe(.cv_v, 0.90),
      .cv_p95  = q_safe(.cv_v, 0.95),
      .sd_p50  = q_safe(.sd_v, 0.50),
      .sd_p85  = q_safe(.sd_v, 0.85),
      .sd_p90  = q_safe(.sd_v, 0.90),
      .sd_p95  = q_safe(.sd_v, 0.95),
      .groups  = "drop"
    ) %>%
    filter(.n_ref >= 20L)
  
  ref_est <- disp_h %>%
    group_by(.estadio) %>%
    summarise(
      .n_ref_g  = n(),
      .cv_p50_g = q_safe(.cv_v, 0.50),
      .cv_p85_g = q_safe(.cv_v, 0.85),
      .cv_p90_g = q_safe(.cv_v, 0.90),
      .cv_p95_g = q_safe(.cv_v, 0.95),
      .sd_p50_g = q_safe(.sd_v, 0.50),
      .sd_p85_g = q_safe(.sd_v, 0.85),
      .sd_p90_g = q_safe(.sd_v, 0.90),
      .sd_p95_g = q_safe(.sd_v, 0.95),
      .groups   = "drop"
    )
  
  res <- list(ref_est_mues = ref_est_mues, ref_est = ref_est, n_total = nrow(disp_h))
  assign(cache_key, res, envir = .CACHE_BASELINE_DISP_2026)
  res
}

# 2. Identificar errores de digitación integrales (Dato vacío, formato, dispersión entre muestras por estadio Campaña 2026)
identificar_errores_digitacion <- function(df, tipo_eval = NULL, df_hist = NULL) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  
  col_lab <- names(df)[grepl("^tipo.*eval|^evalua", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
  if (!is.null(tipo_eval) && !is.na(col_lab)) {
    df <- df[grepl(tipo_eval, df[[col_lab]], ignore.case = TRUE), , drop = FALSE]
  }
  # Excluir filas que el auditor ya validó explícitamente como correctas en Digitación
  col_obs_v <- intersect(c("Observación", "Observacion"), names(df))[1]
  if (!is.na(col_obs_v) && nrow(df) > 0) {
    obs_v <- as.character(df[[col_obs_v]])
    es_val_ok <- !is.na(obs_v) & grepl("Validado correcto\\s*\\(Digitaci|^Validado correcto$", obs_v, ignore.case = TRUE)
    df <- df[!es_val_ok, , drop = FALSE]
  }
  if (nrow(df) == 0) return(tibble())
  
  es_flores <- if (!is.null(tipo_eval)) grepl("flores", tipo_eval, ignore.case = TRUE) else if (!is.na(col_lab)) any(grepl("flores", df[[col_lab]], ignore.case = TRUE)) else FALSE
  
  # A. Regla: Dato Vacío
  cols_obligatorias <- if (es_flores) {
    c("Fecha", "DNI", "Nombres", "Modulo", "Turno", "Valvula", "VARIEDAD", "Punto", "Botones Florales", "Flores")
  } else {
    # Fases: columnas obligatorias (excluye Bayas Cosechables)
    c("Fecha", "DNI", "Nombres", "Modulo", "Turno", "Valvula", "VARIEDAD", "Punto", "Bayas Pequeñas", "Bayas Grandes Verdes", "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras", "Plantas Productivas", "Plantas No Productivas")
  }
  cols_eval <- intersect(cols_obligatorias, names(df))
  
  fila_vacia <- rep(FALSE, nrow(df))
  col_vacia_nombre <- rep("", nrow(df))
  for (col in cols_eval) {
    vals <- df[[col]]
    es_vacio <- is.na(vals) | (is.character(vals) & trimws(vals) == "")
    fila_vacia <- fila_vacia | es_vacio
    col_vacia_nombre[es_vacio & col_vacia_nombre == ""] <- col
  }
  
  # B. Regla: Digitación de formato y valores
  col_dni     <- names(df)[grepl("^dni", names(df), ignore.case = TRUE)][1]
  col_pl_tot  <- names(df)[grepl("^total.*planta", names(df), ignore.case = TRUE)][1]
  
  dni_raw <- if (!is.na(col_dni)) as.character(df[[col_dni]]) else rep("", nrow(df))
  dni_invalido <- is.na(dni_raw) | nchar(gsub("\\D+", "", dni_raw)) != 8
  
  lab_tipo_str <- if (es_flores) "Flores" else "Fases"
  tot_org  <- calcular_total_organos_bd(df, tipo_eval = lab_tipo_str)
  mues_cur <- extraer_muestra_bd(df, tipo_eval = lab_tipo_str)
  org_planta_cur <- ifelse(!is.na(mues_cur) & mues_cur > 0, tot_org / mues_cur, tot_org)
  
  if ("TOTAL ORGANOS" %in% names(df)) {
    df[["TOTAL ORGANOS"]] <- round(tot_org, 1)
  }
  
  organos_cero <- (tot_org == 0)
  outlier_organos <- if (es_flores) (org_planta_cur > 150) else (org_planta_cur > 400)
  
  plantas_tot <- if (!is.na(col_pl_tot)) suppressWarnings(as.numeric(df[[col_pl_tot]])) else rep(NA_real_, nrow(df))
  plantas_cero <- if (!es_flores && any(!is.na(plantas_tot))) (!is.na(plantas_tot) & plantas_tot == 0) else rep(FALSE, nrow(df))
  
  # C. Regla Campaña 2026: Dispersión entre Muestras por Estadio × Tamaño de Muestra (Baseline Empírico CV + SD)
  #    Reemplaza los umbrales fijos P1 vs P2 por percentiles robustos (P85 / P90 / P95) de la Campaña 2026,
  #    con doble candado (CV + SD + volumen mínimo) y detección del punto atípico cuando hay ≥ 3 puntos.
  cl_cur <- extraer_claves_semana_valvula(df)
  cols_est <- obtener_cols_estadios_2026(df, es_flores = es_flores)
  
  disp_sev_vec <- rep("", nrow(df))
  disp_msg_vec <- rep("", nrow(df))
  disp_npt_vec <- rep(1L, nrow(df))
  
  if (length(cols_est) > 0) {
    df_ref_base <- if (!is.null(df_hist) && is.data.frame(df_hist) && nrow(df_hist) > 0) df_hist else df
    bl_2026 <- tryCatch(calcular_baseline_dispersion_2026(df_ref_base, es_flores = es_flores), error = function(e) NULL)
    
    if (!is.null(bl_2026) && nrow(bl_2026$ref_est) > 0) {
      # Construir pool de puntos del lote actual + puntos pares de la misma semana en histórico
      cur_est <- tibble(
        .row_id   = seq_len(nrow(df)),
        .anio_k   = cl_cur$anio_k,
        .sem_k    = cl_cur$sem_k,
        .mod_k    = cl_cur$mod_k,
        .tur_k    = cl_cur$tur_k,
        .val_k    = cl_cur$val_k,
        .pto_num  = cl_cur$pto_k,
        .mues     = mues_cur,
        .mues_grp = ifelse(!is.na(mues_cur) & mues_cur > 0, as.integer(round(mues_cur)), 0L),
        .prio     = 1L
      )
      for (ce in cols_est) {
        v_raw <- suppressWarnings(as.numeric(df[[ce]]))
        cur_est[[ce]] <- ifelse(!is.na(mues_cur) & mues_cur > 0, v_raw / mues_cur, v_raw)
      }
      
      pool_est <- cur_est
      if (!is.null(df_hist) && is.data.frame(df_hist) && nrow(df_hist) > 0) {
        col_lab_h <- names(df_hist)[grepl("^tipo.*eval|^evalua", names(df_hist), ignore.case = TRUE) & !grepl("fecha", names(df_hist), ignore.case = TRUE)][1]
        patron_lab <- if (es_flores) "flores" else "fases"
        sub_h <- if (!is.na(col_lab_h)) df_hist[grepl(patron_lab, df_hist[[col_lab_h]], ignore.case = TRUE), , drop = FALSE] else df_hist
        if (nrow(sub_h) > 0) {
          cl_h <- extraer_claves_semana_valvula(sub_h)
          sems_activas <- unique(paste(cl_cur$anio_k, cl_cur$sem_k, sep = "_"))
          keep_h <- which(paste(cl_h$anio_k, cl_h$sem_k, sep = "_") %in% sems_activas)
          if (length(keep_h) > 0) {
            sub_hk <- sub_h[keep_h, , drop = FALSE]
            mues_h <- extraer_muestra_bd(sub_hk, tipo_eval = lab_tipo_str)
            hist_est <- tibble(
              .row_id   = NA_integer_,
              .anio_k   = cl_h$anio_k[keep_h],
              .sem_k    = cl_h$sem_k[keep_h],
              .mod_k    = cl_h$mod_k[keep_h],
              .tur_k    = cl_h$tur_k[keep_h],
              .val_k    = cl_h$val_k[keep_h],
              .pto_num  = cl_h$pto_k[keep_h],
              .mues     = mues_h,
              .mues_grp = ifelse(!is.na(mues_h) & mues_h > 0, as.integer(round(mues_h)), 0L),
              .prio     = 2L
            )
            for (ce in cols_est) {
              v_raw <- if (ce %in% names(sub_hk)) suppressWarnings(as.numeric(sub_hk[[ce]])) else rep(NA_real_, nrow(sub_hk))
              hist_est[[ce]] <- ifelse(!is.na(mues_h) & mues_h > 0, v_raw / mues_h, v_raw)
            }
            pool_est <- bind_rows(cur_est, hist_est) %>%
              arrange(.prio) %>%
              distinct(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, .pto_num, .keep_all = TRUE)
          }
        }
      }
      
      pool_valid <- pool_est %>%
        filter(!is.na(.sem_k), nzchar(.mod_k), !is.na(.tur_k), !is.na(.val_k), !is.na(.pto_num), .pto_num >= 1L)
      
      if (nrow(pool_valid) >= 2) {
        min_media_eval <- if (es_flores) 1.5 else 2.5
        min_rango_eval <- if (es_flores) 2.0 else 4.0
        
        long_cur <- pool_valid %>%
          pivot_longer(
            cols = all_of(cols_est),
            names_to = ".estadio",
            values_to = ".val_pl",
            values_drop_na = TRUE
          ) %>%
          arrange(.pto_num)
        
        # Evaluar dispersión por (Año, Semana, Módulo, Turno, Válvula, Estadio)
        eval_grp <- long_cur %>%
          group_by(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, .estadio) %>%
          summarise(
            .n_ptos   = n(),
            .mues_grp = as.integer(round(stats::median(.mues_grp, na.rm = TRUE))),
            .media    = mean(.val_pl, na.rm = TRUE),
            .sd_v     = sd(.val_pl, na.rm = TRUE),
            .min_v    = min(.val_pl, na.rm = TRUE),
            .max_v    = max(.val_pl, na.rm = TRUE),
            .ptos_lst = list(.pto_num),
            .vals_lst = list(.val_pl),
            .det_ptos = paste(paste0("P", .pto_num, ": ", round(.val_pl, 1)), collapse = " | "),
            .groups   = "drop"
          ) %>%
          filter(.n_ptos >= 2L, is.finite(.sd_v), is.finite(.media)) %>%
          mutate(
            .rango = .max_v - .min_v,
            .cv_v  = ifelse(.media > 0, 100 * .sd_v / .media, 0)
          ) %>%
          filter(.media >= min_media_eval, .rango >= min_rango_eval) %>%
          left_join(bl_2026$ref_est_mues, by = c(".estadio", ".mues_grp")) %>%
          left_join(bl_2026$ref_est, by = ".estadio") %>%
          mutate(
            .lim_cv_85 = coalesce(.cv_p85, .cv_p85_g),
            .lim_cv_90 = coalesce(.cv_p90, .cv_p90_g),
            .lim_cv_95 = coalesce(.cv_p95, .cv_p95_g),
            .lim_sd_85 = coalesce(.sd_p85, .sd_p85_g),
            .lim_sd_90 = coalesce(.sd_p90, .sd_p90_g),
            .lim_sd_95 = coalesce(.sd_p95, .sd_p95_g),
            .sev_rank = case_when(
              !is.na(.lim_cv_95) & !is.na(.lim_sd_95) & .cv_v > .lim_cv_95 & .sd_v > .lim_sd_95 ~ 3L,
              !is.na(.lim_cv_90) & !is.na(.lim_sd_90) & .cv_v > .lim_cv_90 & .sd_v > .lim_sd_90 ~ 2L,
              !is.na(.lim_cv_85) & !is.na(.lim_sd_85) & .cv_v > .lim_cv_85 & .sd_v > .lim_sd_85 ~ 1L,
              TRUE ~ 0L
            )
          ) %>%
          filter(.sev_rank > 0L)
        
        if (nrow(eval_grp) > 0) {
          # Expandir a nivel de punto afectado (aislando el punto atípico si n >= 3 y hay culpable claro)
          alertas_pto_list <- vector("list", nrow(eval_grp))
          for (i in seq_len(nrow(eval_grp))) {
            ptos_i <- eval_grp$.ptos_lst[[i]]
            vals_i <- eval_grp$.vals_lst[[i]]
            n_i    <- length(ptos_i)
            
            ptos_flag <- ptos_i
            tag_atip  <- ""
            if (n_i >= 3L) {
              dists <- vapply(seq_len(n_i), function(j) abs(vals_i[j] - stats::median(vals_i[-j], na.rm = TRUE)), numeric(1))
              ord_d <- order(dists, decreasing = TRUE)
              if (length(ord_d) >= 2L && dists[ord_d[1]] > 0 && (dists[ord_d[2]] == 0 || (dists[ord_d[1]] / dists[ord_d[2]]) >= 1.6)) {
                ptos_flag <- ptos_i[ord_d[1]]
                tag_atip  <- paste0(" · Atípico: P", ptos_flag)
              }
            }
            
            sev_r <- eval_grp$.sev_rank[i]
            p_lbl <- if (sev_r == 3L) "P95" else if (sev_r == 2L) "P90" else "P85"
            lim_c <- if (sev_r == 3L) eval_grp$.lim_cv_95[i] else if (sev_r == 2L) eval_grp$.lim_cv_90[i] else eval_grp$.lim_cv_85[i]
            lim_s <- if (sev_r == 3L) eval_grp$.lim_sd_95[i] else if (sev_r == 2L) eval_grp$.lim_sd_90[i] else eval_grp$.lim_sd_85[i]
            
            msg_est <- sprintf(
              "%s (%s · CV %.0f%% > %s %.0f%%, SD %.1f > %.1f%s)",
              eval_grp$.estadio[i],
              eval_grp$.det_ptos[i],
              eval_grp$.cv_v[i], p_lbl, lim_c,
              eval_grp$.sd_v[i], lim_s,
              tag_atip
            )
            
            alertas_pto_list[[i]] <- tibble(
              .anio_k   = eval_grp$.anio_k[i],
              .sem_k    = eval_grp$.sem_k[i],
              .mod_k    = eval_grp$.mod_k[i],
              .tur_k    = eval_grp$.tur_k[i],
              .val_k    = eval_grp$.val_k[i],
              .pto_num  = ptos_flag,
              .n_ptos   = eval_grp$.n_ptos[i],
              .sev_rank = sev_r,
              .msg_est  = msg_est
            )
          }
          
          alertas_pto <- bind_rows(alertas_pto_list) %>%
            arrange(desc(.sev_rank)) %>%
            group_by(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, .pto_num) %>%
            summarise(
              .n_ptos   = max(.n_ptos, na.rm = TRUE),
              .sev_rank = max(.sev_rank, na.rm = TRUE),
              .msg_all  = paste0("Dispersión 2026: ", paste(head(.msg_est, 2), collapse = " ; "), if (n() > 2L) paste0(" (+", n() - 2L, " est.)") else ""),
              .groups   = "drop"
            )
          
          cur_join <- cur_est %>%
            select(.row_id, .anio_k, .sem_k, .mod_k, .tur_k, .val_k, .pto_num) %>%
            left_join(alertas_pto, by = c(".anio_k", ".sem_k", ".mod_k", ".tur_k", ".val_k", ".pto_num"))
          
          sev_r_v <- coalesce(cur_join$.sev_rank, 0L)
          disp_sev_vec <- case_when(
            sev_r_v == 3L ~ "Alta (Error)",
            sev_r_v == 2L ~ "Media",
            sev_r_v == 1L ~ "Observación",
            TRUE          ~ ""
          )
          disp_msg_vec <- coalesce(cur_join$.msg_all, "")
          disp_npt_vec <- coalesce(cur_join$.n_ptos, 1L)
        }
      }
    }
  }
  
  es_disp_alta <- disp_sev_vec == "Alta (Error)"
  es_disp_med  <- disp_sev_vec == "Media"
  es_disp_obs  <- disp_sev_vec == "Observación"
  es_disp_any  <- es_disp_alta | es_disp_med | es_disp_obs
  
  df_flags <- df %>%
    mutate(
      .vacio = fila_vacia,
      .col_vacia = col_vacia_nombre,
      .dni_inv = dni_invalido,
      .outlier = outlier_organos,
      .plant_cero = plantas_cero,
      .org_cero = organos_cero,
      .disp_any  = es_disp_any,
      .disp_alta = es_disp_alta,
      .disp_med  = es_disp_med,
      .disp_obs  = es_disp_obs,
      .disp_msg  = disp_msg_vec,
      .n_ptos    = disp_npt_vec,
      .tot_val   = round(tot_org, 1)
    ) %>%
    filter(.vacio | .dni_inv | .outlier | .plant_cero | .org_cero | .disp_any) %>%
    mutate(
      `Tipo de Inconsistencia` = case_when(
        .vacio ~ paste0("Dato vacío (columna '", .col_vacia, "' sin valor obligatorio)"),
        .dni_inv ~ "DNI con longitud inválida (≠ 8 dígitos)",
        .outlier ~ paste0("Valor atípico extremo (TOTAL ÓRGANOS = ", .tot_val, ")"),
        .plant_cero ~ "Total de plantas en 0 (Inconsistencia de planta)",
        .org_cero ~ "Sin órganos registrados (TOTAL ÓRGANOS = 0)",
        .disp_any ~ .disp_msg,
        TRUE ~ "Inconsistencia de digitación"
      ),
      `Categoría` = case_when(
        .vacio ~ "Dato Vacío",
        .disp_any ~ "Dispersión entre Muestras (Campaña 2026)",
        .dni_inv | .plant_cero ~ "Digitación",
        TRUE ~ "Valor Atípico"
      ),
      `Severidad` = case_when(
        .disp_alta | .outlier | .plant_cero ~ "Alta (Error)",
        .vacio | .disp_med ~ "Media",
        .disp_obs ~ "Observación",
        TRUE ~ "Baja"
      )
    ) %>%
    select(-starts_with("."))
  
  df_flags
}

# ==============================================================================
# MOTOR EMPÍRICO DE MALA EVALUACIÓN — CAMPAÑA 2026 (Inter-semanal + Peer Benchmark)
# Calibra percentiles direccionales (P85 / P90 / P95) de exceso de variación vs pares
# de la misma Variedad en la misma semana + diferencia absoluta mínima.
# ==============================================================================
.CACHE_BASELINE_MALA_2026 <- new.env(parent = emptyenv())

calcular_baseline_mala_eval_2026 <- function(hist_weekly_all, es_flores = FALSE) {
  if (is.null(hist_weekly_all) || !is.data.frame(hist_weekly_all) || nrow(hist_weekly_all) < 10) return(NULL)
  
  lab_key <- if (isTRUE(es_flores)) "flores" else "fases"
  sems_ok <- hist_weekly_all$.sem_k[!is.na(hist_weekly_all$.sem_k)]
  cache_key <- paste(
    lab_key,
    nrow(hist_weekly_all),
    if (length(sems_ok) > 0) min(sems_ok) else 0L,
    if (length(sems_ok) > 0) max(sems_ok) else 0L,
    sep = "|"
  )
  if (exists(cache_key, envir = .CACHE_BASELINE_MALA_2026, inherits = FALSE)) {
    return(get(cache_key, envir = .CACHE_BASELINE_MALA_2026, inherits = FALSE))
  }
  
  min_vol_ref <- if (isTRUE(es_flores)) 2.0 else 5.0
  
  trans <- hist_weekly_all %>%
    arrange(.mod_k, .tur_k, .val_k, .anio_k, .sem_k) %>%
    group_by(.mod_k, .tur_k, .val_k) %>%
    mutate(
      .prom_prev = lag(.prom_sem),
      .sem_prev  = lag(.sem_k)
    ) %>%
    ungroup() %>%
    filter(!is.na(.prom_prev), is.finite(.prom_sem), is.finite(.prom_prev)) %>%
    mutate(
      .max_p   = pmax(.prom_sem, .prom_prev),
      .dif_abs = abs(.prom_sem - .prom_prev),
      .var_sym = ifelse(.max_p > 0, 100 * (.prom_sem - .prom_prev) / .max_p, 0)
    ) %>%
    filter(.max_p >= min_vol_ref)
  
  if (nrow(trans) < 10) return(NULL)
  
  # Benchmark de pares en la misma semana: por (Año, Semana, Variedad) si n >= 5, respaldo (Año, Semana)
  peer_var <- trans %>%
    filter(nzchar(.var_k)) %>%
    group_by(.anio_k, .sem_k, .var_k) %>%
    summarise(.n_peer_v = n(), .peer_med_v = stats::median(.var_sym, na.rm = TRUE), .groups = "drop") %>%
    filter(.n_peer_v >= 5L)
  
  peer_sem <- trans %>%
    group_by(.anio_k, .sem_k) %>%
    summarise(.n_peer_s = n(), .peer_med_s = stats::median(.var_sym, na.rm = TRUE), .groups = "drop")
  
  trans_peer <- trans %>%
    left_join(peer_var, by = c(".anio_k", ".sem_k", ".var_k")) %>%
    left_join(peer_sem, by = c(".anio_k", ".sem_k")) %>%
    mutate(
      .peer_med   = coalesce(.peer_med_v, .peer_med_s, 0),
      .exceso_sym = abs(.var_sym - .peer_med),
      .dir_peer   = ifelse(.var_sym < .peer_med, "Caida", "Subida")
    )
  
  q_safe <- function(x, p) as.numeric(stats::quantile(x, probs = p, na.rm = TRUE, names = FALSE, type = 7))
  
  ref_var_dir <- trans_peer %>%
    filter(nzchar(.var_k)) %>%
    group_by(.var_k, .dir_peer) %>%
    summarise(
      .n_ref   = n(),
      .exc_p85 = q_safe(.exceso_sym, 0.85),
      .exc_p90 = q_safe(.exceso_sym, 0.90),
      .exc_p95 = q_safe(.exceso_sym, 0.95),
      .dif_p85 = q_safe(.dif_abs, 0.85),
      .dif_p90 = q_safe(.dif_abs, 0.90),
      .dif_p95 = q_safe(.dif_abs, 0.95),
      .groups  = "drop"
    ) %>%
    filter(.n_ref >= 25L)
  
  ref_dir <- trans_peer %>%
    group_by(.dir_peer) %>%
    summarise(
      .n_ref_g   = n(),
      .exc_p85_g = q_safe(.exceso_sym, 0.85),
      .exc_p90_g = q_safe(.exceso_sym, 0.90),
      .exc_p95_g = q_safe(.exceso_sym, 0.95),
      .dif_p85_g = q_safe(.dif_abs, 0.85),
      .dif_p90_g = q_safe(.dif_abs, 0.90),
      .dif_p95_g = q_safe(.dif_abs, 0.95),
      .groups    = "drop"
    )
  
  res <- list(
    peer_var    = peer_var,
    peer_sem    = peer_sem,
    ref_var_dir = ref_var_dir,
    ref_dir     = ref_dir,
    n_total     = nrow(trans_peer)
  )
  assign(cache_key, res, envir = .CACHE_BASELINE_MALA_2026)
  res
}

# 2B. Identificar Mala Evaluación (agrupado de todos los puntos por Módulo-Turno-Válvula vs Histórico · Empírico 2026)
identificar_mala_evaluacion <- function(df, tipo_eval = NULL, df_hist = NULL, umbral_pct = 30) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  
  col_lab <- names(df)[grepl("^tipo.*eval|^evalua", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
  if (!is.null(tipo_eval) && !is.na(col_lab)) {
    df <- df[grepl(tipo_eval, df[[col_lab]], ignore.case = TRUE), , drop = FALSE]
  }
  # Excluir filas que el auditor ya validó explícitamente como correctas en Mala Evaluación
  col_obs_v <- intersect(c("Observación", "Observacion"), names(df))[1]
  if (!is.na(col_obs_v) && nrow(df) > 0) {
    obs_v <- as.character(df[[col_obs_v]])
    es_val_ok <- !is.na(obs_v) & grepl("Validado correcto\\s*\\(Mala|^Validado correcto$", obs_v, ignore.case = TRUE)
    df <- df[!es_val_ok, , drop = FALSE]
  }
  if (nrow(df) == 0) return(tibble())
  
  es_flores <- if (!is.null(tipo_eval)) grepl("flores", tipo_eval, ignore.case = TRUE) else if (!is.na(col_lab)) any(grepl("flores", df[[col_lab]], ignore.case = TRUE)) else FALSE
  patron_lab <- if (es_flores) "flores" else "fases"
  lab_tipo_str <- if (es_flores) "Flores" else "Fases"
  # Umbral mínimo absoluto en órganos por planta (Σ órganos / Σ muestra)
  min_diff_abs <- if (es_flores) 1.5 else 5.0
  
  # Extraer claves, totales de órganos y número de muestras del lote actual
  cl_cur   <- extraer_claves_semana_valvula(df)
  tot_cur  <- calcular_total_organos_bd(df, tipo_eval = lab_tipo_str)
  mues_cur <- extraer_muestra_bd(df, tipo_eval = lab_tipo_str)
  
  col_dni <- names(df)[grepl("^dni", names(df), ignore.case = TRUE)][1]
  col_nom <- names(df)[grepl("^nom", names(df), ignore.case = TRUE)][1]
  col_var <- names(df)[grepl("^varie", names(df), ignore.case = TRUE)][1]
  
  dni_vec <- if (!is.na(col_dni)) as.character(as.integer(suppressWarnings(as.numeric(df[[col_dni]])))) else rep("", nrow(df))
  nom_vec <- if (!is.na(col_nom)) trimws(as.character(df[[col_nom]])) else rep("", nrow(df))
  var_vec <- if (!is.na(col_var)) toupper(trimws(as.character(df[[col_var]]))) else rep("", nrow(df))
  
  df_cur_norm <- tibble(
    .anio_k = cl_cur$anio_k,
    .sem_k  = cl_cur$sem_k,
    .fec_d  = cl_cur$fec_d,
    .mod_k  = cl_cur$mod_k,
    .tur_k  = cl_cur$tur_k,
    .val_k  = cl_cur$val_k,
    .pto_k  = cl_cur$pto_k,
    .var_k  = var_vec,
    .dni_k  = ifelse(is.na(dni_vec), "", dni_vec),
    .nom_k  = ifelse(is.na(nom_vec), "", nom_vec),
    .tot    = tot_cur,
    .mues   = mues_cur,
    .prio   = 1L
  ) %>%
    filter(!is.na(.sem_k), nzchar(.mod_k), !is.na(.tur_k), !is.na(.val_k))
  
  if (nrow(df_cur_norm) == 0) return(tibble())
  
  calc_org_pl_grp <- function(tot_v, mues_v) {
    s_m <- sum(mues_v[!is.na(mues_v) & mues_v > 0], na.rm = TRUE)
    if (s_m > 0) round(sum(tot_v, na.rm = TRUE) / s_m, 1) else round(mean(tot_v, na.rm = TRUE), 1)
  }
  
  # Agrupar todos los puntos del lote actual por (Año, Semana, Modulo, Turno, Valvula):
  # Fórmula ACP: Σ(órganos de ambos puntos) / Σ(muestras de ambos puntos)
  cur_agg <- df_cur_norm %>%
    group_by(.anio_k, .sem_k, .mod_k, .tur_k, .val_k) %>%
    summarise(
      Fecha_Date   = if (any(!is.na(.fec_d))) max(.fec_d, na.rm = TRUE) else as.Date(NA),
      VARIEDAD     = {
        vs <- unique(.var_k[nzchar(.var_k)])
        if (length(vs) > 0) vs[1] else ""
      },
      DNI          = {
        ds <- unique(.dni_k[nzchar(.dni_k)])
        if (length(ds) > 0) paste(ds, collapse = " / ") else "-"
      },
      Nombres      = {
        ns <- unique(.nom_k[nzchar(.nom_k)])
        if (length(ns) > 0) paste(ns, collapse = " / ") else "-"
      },
      `Puntos`     = n(),
      `Detalle Puntos` = {
        ps <- sort(unique(na.omit(.pto_k)))
        if (length(ps) > 0) paste0("P", ps, collapse = ", ") else "-"
      },
      `Prom. Actual` = calc_org_pl_grp(.tot, .mues),
      .groups = "drop"
    )
  
  # Construir histórico semanal agrupado por (Año, Semana, Modulo, Turno, Valvula)
  df_hist_norm <- tibble()
  if (!is.null(df_hist) && is.data.frame(df_hist) && nrow(df_hist) > 0) {
    col_lab_h <- names(df_hist)[grepl("^tipo.*eval|^evalua", names(df_hist), ignore.case = TRUE) & !grepl("fecha", names(df_hist), ignore.case = TRUE)][1]
    sub_h <- if (!is.na(col_lab_h)) df_hist[grepl(patron_lab, df_hist[[col_lab_h]], ignore.case = TRUE), , drop = FALSE] else df_hist
    if (nrow(sub_h) > 0) {
      cl_h   <- extraer_claves_semana_valvula(sub_h)
      tot_h  <- calcular_total_organos_bd(sub_h, tipo_eval = lab_tipo_str)
      mues_h <- extraer_muestra_bd(sub_h, tipo_eval = lab_tipo_str)
      col_var_h <- names(sub_h)[grepl("^varie", names(sub_h), ignore.case = TRUE)][1]
      var_h <- if (!is.na(col_var_h)) toupper(trimws(as.character(sub_h[[col_var_h]]))) else rep("", nrow(sub_h))
      df_hist_norm <- tibble(
        .anio_k = cl_h$anio_k,
        .sem_k  = cl_h$sem_k,
        .fec_d  = cl_h$fec_d,
        .mod_k  = cl_h$mod_k,
        .tur_k  = cl_h$tur_k,
        .val_k  = cl_h$val_k,
        .pto_k  = cl_h$pto_k,
        .var_k  = ifelse(is.na(var_h), "", var_h),
        .tot    = tot_h,
        .mues   = mues_h,
        .prio   = 2L
      ) %>%
        filter(!is.na(.sem_k), nzchar(.mod_k), !is.na(.tur_k), !is.na(.val_k))
    }
  }
  
  # Combinar actual + histórico deduplicando mismo (Año, Semana, Modulo, Turno, Valvula, Punto)
  hist_all_pts <- bind_rows(
    df_cur_norm %>% select(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, .pto_k, .var_k, .tot, .mues, .prio),
    df_hist_norm %>% select(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, .pto_k, .var_k, .tot, .mues, .prio)
  ) %>%
    arrange(.prio) %>%
    distinct(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, .pto_k, .keep_all = TRUE)
  
  hist_weekly <- hist_all_pts %>%
    group_by(.anio_k, .sem_k, .mod_k, .tur_k, .val_k) %>%
    summarise(
      .var_k     = {
        vs <- unique(.var_k[nzchar(.var_k)])
        if (length(vs) > 0) vs[1] else ""
      },
      .prom_sem  = calc_org_pl_grp(.tot, .mues),
      .n_pts_sem = n(),
      .groups = "drop"
    )
  
  # Baseline empírico Campaña 2026 (inter-semanal + ajuste por pares de la misma Variedad y Semana)
  bl_mala <- tryCatch(calcular_baseline_mala_eval_2026(hist_weekly, es_flores = es_flores), error = function(e) NULL)
  
  # Cruzar cada válvula evaluada en el lote actual contra sus semanas previas en el histórico
  comp <- cur_agg %>%
    inner_join(
      hist_weekly %>% select(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, .prom_sem, .n_pts_sem),
      by = c(".mod_k", ".tur_k", ".val_k"),
      suffix = c("", "_h"),
      relationship = "many-to-many"
    ) %>%
    filter(.anio_k_h < .anio_k | (.anio_k_h == .anio_k & .sem_k_h < .sem_k))
  
  if (nrow(comp) == 0) return(tibble())
  
  comp_base <- comp %>%
    arrange(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, desc(.anio_k_h), desc(.sem_k_h)) %>%
    group_by(.anio_k, .sem_k, .mod_k, .tur_k, .val_k, Fecha_Date, VARIEDAD, DNI, Nombres, `Puntos`, `Detalle Puntos`, `Prom. Actual`) %>%
    summarise(
      .sem_prev     = first(.sem_k_h),
      .anio_prev    = first(.anio_k_h),
      `Prom. Anterior` = first(.prom_sem),
      `Prom. Hist. (4 sem)` = round(mean(head(.prom_sem, 4), na.rm = TRUE), 1),
      .n_sems_prev  = n(),
      .groups = "drop"
    ) %>%
    mutate(
      .max_p       = pmax(`Prom. Actual`, `Prom. Anterior`),
      .dif_abs     = abs(`Prom. Actual` - `Prom. Anterior`),
      .dif_signed  = round(`Prom. Actual` - `Prom. Anterior`, 1),
      .var_max_pct = ifelse(.max_p > 0, round((.dif_abs / .max_p) * 100, 1), 0),
      .var_sym     = ifelse(.max_p > 0, 100 * (`Prom. Actual` - `Prom. Anterior`) / .max_p, 0),
      .var_dir_pct = ifelse(
        `Prom. Anterior` > 0,
        round(((`Prom. Actual` - `Prom. Anterior`) / `Prom. Anterior`) * 100, 1),
        NA_real_
      )
    )
  
  if (!is.null(bl_mala) && nrow(bl_mala$ref_dir) > 0) {
    # Sensibilidad controlada por el slider umbral_pct (default 30 => P90 Media / P95 Alta)
    u_num <- suppressWarnings(as.numeric(umbral_pct))
    if (is.na(u_num)) u_num <- 30
    modo_sens <- if (u_num <= 25) "alto" else if (u_num > 35) "estricto" else "normal"
    
    comp_eval <- comp_base %>%
      mutate(.var_k = VARIEDAD) %>%
      left_join(bl_mala$peer_var, by = c(".anio_k", ".sem_k", ".var_k")) %>%
      left_join(bl_mala$peer_sem, by = c(".anio_k", ".sem_k")) %>%
      mutate(
        .peer_med   = coalesce(.peer_med_v, .peer_med_s, 0),
        .exceso_sym = abs(.var_sym - .peer_med),
        .dir_peer   = ifelse(.var_sym < .peer_med, "Caida", "Subida")
      ) %>%
      left_join(bl_mala$ref_var_dir, by = c(".var_k", ".dir_peer")) %>%
      left_join(bl_mala$ref_dir, by = ".dir_peer") %>%
      mutate(
        .lim_exc_85 = coalesce(.exc_p85, .exc_p85_g),
        .lim_exc_90 = coalesce(.exc_p90, .exc_p90_g),
        .lim_exc_95 = coalesce(.exc_p95, .exc_p95_g),
        .lim_dif_85 = coalesce(.dif_p85, .dif_p85_g),
        .lim_dif_90 = coalesce(.dif_p90, .dif_p90_g),
        .lim_dif_95 = coalesce(.dif_p95, .dif_p95_g),
        .sev_rank = case_when(
          .dif_abs < min_diff_abs ~ 0L,
          modo_sens == "estricto" & .exceso_sym > .lim_exc_95 & .dif_abs > .lim_dif_95 ~ 2L,
          modo_sens == "normal"   & .exceso_sym > .lim_exc_95 & .dif_abs > .lim_dif_95 ~ 2L,
          modo_sens == "normal"   & .exceso_sym > .lim_exc_90 & .dif_abs > .lim_dif_90 ~ 1L,
          modo_sens == "alto"     & .exceso_sym > .lim_exc_90 & .dif_abs > .lim_dif_90 ~ 2L,
          modo_sens == "alto"     & .exceso_sym > .lim_exc_85 & .dif_abs > .lim_dif_85 ~ 1L,
          TRUE ~ 0L
        )
      ) %>%
      filter(.sev_rank > 0L) %>%
      mutate(
        .direccion = ifelse(.dir_peer == "Caida", "Caída anómala", "Salto anómalo"),
        .p_lbl = case_when(
          .sev_rank == 2L & modo_sens == "alto" ~ "P90",
          .sev_rank == 2L                       ~ "P95",
          modo_sens == "alto"                   ~ "P85",
          TRUE                                  ~ "P90"
        ),
        .lim_exc_uso = case_when(
          .sev_rank == 2L & modo_sens == "alto" ~ .lim_exc_90,
          .sev_rank == 2L                       ~ .lim_exc_95,
          modo_sens == "alto"                   ~ .lim_exc_85,
          TRUE                                  ~ .lim_exc_90
        ),
        .var_txt = ifelse(!is.na(.var_dir_pct), sprintf("%+.1f%%", .var_dir_pct), "Nuevo registro vs 0"),
        `Observación` = sprintf(
          "%s vs S%d (%.1f → %.1f órg./pl. · %s | pares %+.0f%% · Exc. %.0f%% > %s %.0f%%)",
          .direccion, .sem_prev, `Prom. Anterior`, `Prom. Actual`, .var_txt,
          .peer_med, .exceso_sym, .p_lbl, .lim_exc_uso
        ),
        `Severidad` = ifelse(.sev_rank == 2L, "Alta (Error)", "Media")
      )
  } else {
    comp_eval <- comp_base %>%
      filter(.var_max_pct >= umbral_pct, .dif_abs >= min_diff_abs) %>%
      mutate(
        .direccion = ifelse(`Prom. Actual` < `Prom. Anterior`, "Caída brusca", "Salto atípico"),
        .var_txt   = ifelse(!is.na(.var_dir_pct), sprintf("%+.1f%%", .var_dir_pct), "Nuevo registro vs 0"),
        `Observación` = sprintf(
          "%s vs S%d (%.1f → %.1f órg./pl. • %s | Δ %.1f%%)",
          .direccion, .sem_prev, `Prom. Anterior`, `Prom. Actual`, .var_txt, .var_max_pct
        ),
        `Severidad` = ifelse(.var_max_pct > 50, "Alta (Error)", "Media")
      )
  }
  
  res <- comp_eval %>%
    mutate(
      Semana = paste0("Sem ", .sem_k),
      `Sem. Ant.` = paste0("Sem ", .sem_prev),
      Fecha = ifelse(!is.na(Fecha_Date), format(Fecha_Date, "%d/%m/%Y"), paste0("Sem ", .sem_k)),
      Modulo = .mod_k,
      Turno = .tur_k,
      Valvula = .val_k,
      `Var. vs Anterior (%)` = .var_txt,
      `Δ Máx (%)` = .var_max_pct,
      `Semanas Hist.` = .n_sems_prev
    ) %>%
    arrange(desc(`Severidad` == "Alta (Error)"), desc(`Δ Máx (%)`), desc(.dif_abs)) %>%
    select(
      `Severidad`, Semana, Fecha, Modulo, Turno, Valvula, VARIEDAD,
      `Puntos`, `Detalle Puntos`, DNI, Nombres,
      `Sem. Ant.`, `Prom. Anterior`, `Prom. Actual`, `Var. vs Anterior (%)`, `Δ Máx (%)`,
      `Prom. Hist. (4 sem)`, `Semanas Hist.`, `Observación`
    )
  
  res
}

# 3. Identificar evaluaciones No Programadas, Días Posteriores a Hoy (ej. Viernes) y Muestras Incompletas
identificar_no_programados_y_muestra <- function(df, tipo_eval = NULL, prog = NULL) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  
  col_lab <- names(df)[grepl("^tipo.*eval|^evalua", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
  if (!is.null(tipo_eval) && !is.na(col_lab)) {
    df <- df[grepl(tipo_eval, df[[col_lab]], ignore.case = TRUE), , drop = FALSE]
  }
  if (nrow(df) == 0) return(tibble())
  
  es_flores <- if (!is.null(tipo_eval)) grepl("flores", tipo_eval, ignore.case = TRUE) else FALSE
  labor_nombre <- if (es_flores) "Conteo de Flores" else "Conteo de Fases"
  
  col_feval <- if ("Fecha" %in% names(df)) "Fecha" else if ("Fecha de Evaluación" %in% names(df)) "Fecha de Evaluación" else names(df)[grepl("^fecha", names(df), ignore.case = TRUE)][1]
  col_sem   <- if ("Semana_Num" %in% names(df)) "Semana_Num" else if ("Semana" %in% names(df)) "Semana" else NA_character_
  col_mod   <- names(df)[grepl("^modul", names(df), ignore.case = TRUE)][1]
  col_tur   <- names(df)[grepl("^turno", names(df), ignore.case = TRUE)][1]
  col_val   <- names(df)[grepl("^valv", names(df), ignore.case = TRUE)][1]
  col_var   <- names(df)[grepl("^varie", names(df), ignore.case = TRUE)][1]
  col_pto   <- names(df)[grepl("^punto", names(df), ignore.case = TRUE)][1]
  col_dni   <- names(df)[grepl("^dni", names(df), ignore.case = TRUE)][1]
  col_nom   <- names(df)[grepl("^nom", names(df), ignore.case = TRUE)][1]
  
  f_date  <- extraer_solo_fecha(df[[col_feval]])
  f_str   <- as.character(f_date)
  sem_num <- if (!is.na(col_sem)) {
    suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(df[[col_sem]]))))
  } else {
    suppressWarnings(as.integer(lubridate::isoweek(f_date)))
  }
  sem_num <- ifelse(is.na(sem_num) & !is.na(f_date), as.integer(lubridate::isoweek(f_date)), sem_num)
  
  dni_str <- as.character(as.integer(suppressWarnings(as.numeric(df[[col_dni]]))))
  hoy_lima <- as.Date(lubridate::now(tzone = "America/Lima"), tz = "America/Lima")
  sem_hoy  <- as.integer(lubridate::isoweek(hoy_lima))
  wday_hoy <- as.integer(lubridate::wday(hoy_lima, week_start = 1))
  dias_esp <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
  dia_hoy_lbl <- dias_esp[pmin(pmax(wday_hoy, 1L), 7L)]
  
  df_cruce <- df %>%
    mutate(
      .f_date    = f_date,
      .f_clean   = f_str,
      .sem_clean = sem_num,
      .mod_clean = sub("\\.0+$", "", trimws(as.character(.data[[col_mod]]))),
      .tur_clean = suppressWarnings(as.numeric(.data[[col_tur]])),
      .val_clean = suppressWarnings(as.numeric(.data[[col_val]])),
      .var_clean = if (!is.na(col_var)) toupper(trimws(as.character(.data[[col_var]]))) else "",
      .pto_clean = suppressWarnings(as.integer(.data[[col_pto]])),
      .dni_clean = dni_str,
      .nom_clean = as.character(.data[[col_nom]])
    )
  
  # Base de programación semanal para esa labor (cruce por Semana + Módulo + Turno + Válvula + Variedad)
  if (!is.null(prog) && nrow(prog) > 0) {
    p_labor <- prog %>%
      filter(Labor == labor_nombre) %>%
      mutate(
        .sem_prog   = suppressWarnings(as.integer(Semana_Num)),
        .f_prog_d   = as.Date(Fecha_Programada),
        .f_prog     = as.character(as.Date(Fecha_Programada)),
        .dia_prog   = as.character(Dia_Programado),
        .mod_prog   = sub("\\.0+$", "", trimws(as.character(Modulo))),
        .tur_prog   = suppressWarnings(as.numeric(Turno)),
        .val_prog   = suppressWarnings(as.numeric(Valvula)),
        .var_prog   = toupper(trimws(as.character(Variedad))),
        .pts_prog   = if ("Puntos_Programados" %in% names(prog)) coalesce(as.integer(Puntos_Programados), 2L) else 2L,
        .dni_prog   = as.character(as.integer(suppressWarnings(as.numeric(DNI_o_Codigo)))),
        .nom_prog   = as.character(Trabajador),
        .lider_prog = as.character(Lider_Modulo)
      ) %>%
      arrange(.f_prog_d) %>%
      distinct(.sem_prog, .mod_prog, .tur_prog, .val_prog, .var_prog, .keep_all = TRUE) %>%
      select(starts_with("."))
    
    cruce <- df_cruce %>%
      left_join(
        p_labor,
        by = c(".sem_clean" = ".sem_prog", ".mod_clean" = ".mod_prog", ".tur_clean" = ".tur_prog", ".val_clean" = ".val_prog", ".var_clean" = ".var_prog")
      )
  } else {
    cruce <- df_cruce %>%
      mutate(
        .f_prog_d   = as.Date(NA),
        .f_prog     = NA_character_,
        .dia_prog   = NA_character_,
        .pts_prog   = 2L,
        .dni_prog   = NA_character_,
        .nom_prog   = NA_character_,
        .lider_prog = NA_character_
      )
  }
  
  pts_por_valvula <- df_cruce %>%
    group_by(.sem_clean, .mod_clean, .tur_clean, .val_clean, .var_clean) %>%
    summarise(
      .total_pts   = n_distinct(.pto_clean),
      .total_filas = n(),
      .groups      = "drop"
    )
  
  cruce <- cruce %>%
    left_join(pts_por_valvula, by = c(".sem_clean", ".mod_clean", ".tur_clean", ".val_clean", ".var_clean"))
  
  cruce_incidencias <- cruce %>%
    mutate(
      .pts_esp            = coalesce(.pts_prog, 2L),
      .wday_eval          = suppressWarnings(as.integer(lubridate::wday(.f_date, week_start = 1))),
      .dia_eval_lbl       = ifelse(!is.na(.wday_eval) & .wday_eval >= 1L & .wday_eval <= 7L, dias_esp[.wday_eval], ""),
      .wday_prog          = map_dia_a_num(.dia_prog),
      .es_fecha_futura    = (!is.na(.f_date) & .f_date > hoy_lima) |
                            (!is.na(.f_prog_d) & .f_prog_d > hoy_lima) |
                            (is.na(.f_prog_d) & !is.na(.sem_clean) & .sem_clean == sem_hoy & !is.na(.wday_prog) & .wday_prog > wday_hoy),
      .es_no_prog_valvula = is.na(.dni_prog),
      .es_eval_distinto   = !is.na(.dni_prog) & !is.na(.dni_clean) & (.dni_clean != .dni_prog),
      .es_muestra_incomp  = .total_pts < .pts_esp,
      .es_muestra_exced   = .total_filas > .pts_esp
    ) %>%
    filter(.es_fecha_futura | .es_no_prog_valvula | .es_eval_distinto | .es_muestra_incomp | .es_muestra_exced) %>%
    mutate(
      `Tipo de Incidencia` = case_when(
        .es_fecha_futura & !is.na(.dia_prog) & !is.na(.wday_prog) & .wday_prog > wday_hoy ~
          sprintf("Error día futuro: Programado para %s (solo permitido hasta hoy %s)", .dia_prog, dia_hoy_lbl),
        .es_fecha_futura ~
          sprintf("Error día futuro: Evaluado con fecha posterior a hoy (%s > Hoy %s)",
                  ifelse(nzchar(.dia_eval_lbl), paste0(.dia_eval_lbl, " ", .f_clean), .f_clean),
                  format(hoy_lima, "%Y-%m-%d")),
        .es_no_prog_valvula ~ "Ejecutado sin programación (Válvula no programada en la semana)",
        .es_muestra_incomp  ~ paste0("Muestra incompleta (", .total_pts, " de ", .pts_esp, ifelse(.pts_esp == 1L, " punto ejecutado)", " puntos ejecutados)")),
        .es_muestra_exced   ~ paste0(
          "Muestra sobrante (", .total_filas, " de ", .pts_esp,
          ifelse(.pts_esp == 1L, " punto programado", " puntos programados"),
          ifelse(.total_filas > .total_pts, " · punto repetido)", ")")
        ),
        .es_eval_distinto   ~ paste0("Evaluador no programado (Programado: ", .nom_prog, ")"),
        TRUE ~ "Incidencia de programación"
      ),
      `Programado a`   = ifelse(is.na(.nom_prog), "No programado", .nom_prog),
      `DNI Programado` = ifelse(is.na(.dni_prog), "-", .dni_prog),
      `Día Programado` = ifelse(is.na(.dia_prog), "Sin programación", .dia_prog),
      `Líder Módulo`   = ifelse(is.na(.lider_prog), "-", .lider_prog),
      `Severidad`      = case_when(
        .es_fecha_futura    ~ "Crítica",
        .es_no_prog_valvula ~ "Alta",
        .es_muestra_incomp  ~ "Alta",
        .es_muestra_exced   ~ "Alta",
        .es_eval_distinto   ~ "Media",
        TRUE ~ "Baja"
      )
    ) %>%
    select(-starts_with("."))
  
  cruce_incidencias
}

# 4. Ranking de Evaluadores ("Los que más cuentan")
generar_ranking_evaluadores <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  
  col_dni <- names(df)[grepl("^dni", names(df), ignore.case = TRUE)][1]
  col_nom <- names(df)[grepl("^nom", names(df), ignore.case = TRUE)][1]
  col_mod <- names(df)[grepl("^modul", names(df), ignore.case = TRUE)][1]
  col_tur <- names(df)[grepl("^turno", names(df), ignore.case = TRUE)][1]
  col_val <- names(df)[grepl("^valv", names(df), ignore.case = TRUE)][1]
  col_lab <- names(df)[grepl("^tipo.*eval|^evalua", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
  
  tot_org <- calcular_total_organos_bd(df)
  
  df_norm <- df %>%
    mutate(
      .dni = as.character(as.integer(suppressWarnings(as.numeric(.data[[col_dni]])))),
      .nom = trimws(as.character(.data[[col_nom]])),
      .lab = tolower(trimws(as.character(.data[[col_lab]]))),
      .org = tot_org,
      .val_uid = paste(.data[[col_mod]], .data[[col_tur]], .data[[col_val]], sep = "_")
    )
  df_norm$.org[is.na(df_norm$.org)] <- 0
  
  ranking <- df_norm %>%
    group_by(.dni, .nom) %>%
    summarise(
      `Total Órganos Contados` = sum(.org, na.rm = TRUE),
      `Puntos Evaluados` = n(),
      `Válvulas Evaluadas` = n_distinct(.val_uid),
      `Órganos Flores` = sum(.org[grepl("flores", .lab)], na.rm = TRUE),
      `Órganos Fases` = sum(.org[grepl("fases", .lab)], na.rm = TRUE),
      `Promedio Órganos / Punto` = round(`Total Órganos Contados` / `Puntos Evaluados`, 1),
      .groups = "drop"
    ) %>%
    arrange(desc(`Total Órganos Contados`)) %>%
    mutate(
      Puesto = row_number(),
      `Ranking` = paste0("#", Puesto)
    ) %>%
    rename(DNI = .dni, `Evaluador` = .nom) %>%
    select(`Ranking`, DNI, `Evaluador`, `Total Órganos Contados`, `Válvulas Evaluadas`, `Puntos Evaluados`, `Promedio Órganos / Punto`, `Órganos Flores`, `Órganos Fases`)
  
  ranking
}

# ==============================================================================
# REGISTRO DE ERRORES ORIGINALES & MOTOR DE EDICIÓN REACTIVA DE DATOS (BD)
# ==============================================================================

crear_registro_errores_vacio <- function() {
  tibble(
    ID_Error               = character(0),
    Fecha_Hora_Registro    = character(0),
    Semana_Num             = integer(0),
    Semana                 = character(0),
    Fecha                  = character(0),
    DNI                    = character(0),
    Nombres                = character(0),
    Modulo                 = character(0),
    Turno                  = numeric(0),
    Valvula                = numeric(0),
    VARIEDAD               = character(0),
    Punto                  = integer(0),
    Labor                  = character(0),
    Categoria_Error        = character(0),
    Severidad              = character(0),
    Detalle_Error_Original = character(0),
    Valores_Originales     = character(0),
    Valores_Corregidos     = character(0),
    Observacion_Datos      = character(0),
    Estado_Error           = character(0)
  )
}

cargar_registro_errores_rds <- function(ruta_local = RUTA_ERRORES_RDS_LOCAL,
                                        ruta_drive = RUTA_ERRORES_RDS_DRIVE_G,
                                        access_token = getOption("conteo_oauth_token", NULL)) {
  tiene_drive_g <- dir.exists(DIR_CONTEO_DRIVE_G)
  if (tiene_drive_g && file.exists(ruta_drive)) {
    if (!file.exists(ruta_local)) {
      tryCatch(file.copy(ruta_drive, ruta_local, overwrite = TRUE), error = function(e) NULL)
    } else {
      ig <- file.info(ruta_drive)
      il <- file.info(ruta_local)
      if (!is.na(ig$mtime) && !is.na(il$mtime) && ig$mtime > il$mtime) {
        tryCatch(file.copy(ruta_drive, ruta_local, overwrite = TRUE), error = function(e) NULL)
      }
    }
  } else if (!tiene_drive_g && nzchar(ID_DRIVE_ERRORES_ACTIVO)) {
    tryCatch(
      descargar_archivo_drive_autenticado(
        id_archivo   = ID_DRIVE_ERRORES_ACTIVO,
        destino      = ruta_local,
        access_token = access_token,
        min_bytes    = 50
      ),
      error = function(e) FALSE
    )
  }
  if (file.exists(ruta_local)) {
    df <- tryCatch(readRDS(ruta_local), error = function(e) NULL)
    if (!is.null(df) && is.data.frame(df) && all(names(crear_registro_errores_vacio()) %in% names(df))) {
      return(as_tibble(df))
    }
  }
  crear_registro_errores_vacio()
}

guardar_registro_errores_rds <- function(df_reg,
                                         ruta_local = RUTA_ERRORES_RDS_LOCAL,
                                         ruta_drive = RUTA_ERRORES_RDS_DRIVE_G,
                                         access_token = getOption("conteo_oauth_token", NULL)) {
  if (is.null(df_reg) || !is.data.frame(df_reg)) df_reg <- crear_registro_errores_vacio()
  tryCatch(saveRDS(df_reg, ruta_local), error = function(e) NULL)
  tiene_drive_g <- dir.exists(DIR_CONTEO_DRIVE_G)
  if (tiene_drive_g) {
    tryCatch(file.copy(ruta_local, ruta_drive, overwrite = TRUE), error = function(e) NULL)
  } else if (!is.null(access_token) && nzchar(trimws(access_token)) && nzchar(ID_DRIVE_ERRORES_ACTIVO)) {
    tryCatch(
      subir_archivo_drive_autenticado(
        id_archivo   = ID_DRIVE_ERRORES_ACTIVO,
        ruta_local   = ruta_local,
        access_token = access_token,
        mime_type    = "application/octet-stream"
      ),
      error = function(e) NULL
    )
  }
  invisible(df_reg)
}

# Formatea un resumen legible de los conteos de órganos de una fila BD
resumir_valores_organos_fila <- function(fila, es_flores = NULL) {
  if (is.null(fila) || !is.data.frame(fila) || nrow(fila) == 0) return("-")
  r <- fila[1, , drop = FALSE]
  nms <- names(r)
  if (is.null(es_flores)) {
    col_l <- nms[grepl("^tipo.*eval|^evalua|^labor", nms, ignore.case = TRUE) & !grepl("fecha", nms, ignore.case = TRUE)][1]
    es_flores <- if (!is.na(col_l)) grepl("flores", as.character(r[[col_l]][1]), ignore.case = TRUE) else TRUE
  }
  val_n <- function(cn) {
    if (cn %in% nms) {
      v <- suppressWarnings(as.numeric(r[[cn]][1]))
      if (!is.na(v)) round(v, 1) else 0
    } else 0
  }
  tot <- round(calcular_total_organos_bd(r)[1], 1)
  mues_v <- extraer_muestra_bd(r, tipo_eval = if (isTRUE(es_flores)) "Flores" else "Fases")[1]
  if (is.na(mues_v)) mues_v <- val_n("Muestra")
  if (isTRUE(es_flores)) {
    sprintf(
      "Botones: %s | Flores: %s | Yemas: %s | Muestra: %s | Total: %s",
      val_n("Botones Florales"), val_n("Flores"), val_n("Yemas Hinchadas"), mues_v, tot
    )
  } else {
    pl_t <- val_n("Plantas Productivas") + val_n("Plantas No Productivas")
    sprintf(
      "B.Peq: %s | B.Gr: %s | F1: %s | F2: %s | Cremas: %s | Maduras: %s | Cosech: %s | Plantas: %s | Muestra: %s | Total: %s",
      val_n("Bayas Pequeñas"), val_n("Bayas Grandes Verdes"),
      val_n("Fase 1"), val_n("Fase 2"), val_n("Bayas Cremas"), val_n("Bayas Maduras"),
      val_n("Bayas Cosechables"), pl_t, mues_v, tot
    )
  }
}

generar_id_error_unico <- function(sem_num, mod, tur, val, pto, labor, dni, cat_err) {
  mod_c <- sub("\\.0+$", "", trimws(as.character(mod)))
  tur_c <- ifelse(is.na(suppressWarnings(as.numeric(tur))), trimws(as.character(tur)), as.character(suppressWarnings(as.numeric(tur))))
  val_c <- ifelse(is.na(suppressWarnings(as.numeric(val))), trimws(as.character(val)), as.character(suppressWarnings(as.numeric(val))))
  pto_c <- ifelse(is.na(pto) | !nzchar(as.character(pto)), "ALL", as.character(suppressWarnings(as.integer(pto))))
  dni_c <- ifelse(is.na(dni) | !nzchar(as.character(dni)), "-", trimws(as.character(dni)))
  lab_c <- ifelse(grepl("fases", as.character(labor), ignore.case = TRUE), "FASES", "FLORES")
  paste(coalesce(as.integer(sem_num), 0L), mod_c, tur_c, val_c, pto_c, lab_c, dni_c, toupper(trimws(as.character(cat_err))), sep = "|")
}

# Upsert al Registro de Errores Originales (preserva siempre el valor y detalle original de la 1ra detección)
registrar_lote_errores_originales <- function(df_reg_actual, df_nuevos, es_correccion = FALSE, guardar_disco = TRUE) {
  if (is.null(df_reg_actual) || !is.data.frame(df_reg_actual) || nrow(df_reg_actual) == 0) {
    df_reg_actual <- crear_registro_errores_vacio()
  }
  if (is.null(df_nuevos) || !is.data.frame(df_nuevos) || nrow(df_nuevos) == 0) {
    return(df_reg_actual)
  }
  
  df_nuevos <- df_nuevos %>%
    filter(!is.na(ID_Error) & nzchar(ID_Error)) %>%
    distinct(ID_Error, .keep_all = TRUE)
  
  if (nrow(df_nuevos) == 0) return(df_reg_actual)
  
  if (nrow(df_reg_actual) == 0) {
    res <- df_nuevos
    if (isTRUE(guardar_disco)) guardar_registro_errores_rds(res)
    return(res)
  }
  
  pos <- match(df_nuevos$ID_Error, df_reg_actual$ID_Error)
  es_nuevo <- is.na(pos)
  
  # Actualizar existentes cuando es una corrección explícita (manteniendo intacto el valor original)
  if (any(!es_nuevo)) {
    idx_nuevos_exist <- which(!es_nuevo)
    for (i in idx_nuevos_exist) {
      r_pos <- pos[i]
      if (isTRUE(es_correccion)) {
        df_reg_actual$Valores_Corregidos[r_pos]  <- df_nuevos$Valores_Corregidos[i]
        df_reg_actual$Observacion_Datos[r_pos]   <- df_nuevos$Observacion_Datos[i]
        df_reg_actual$Estado_Error[r_pos]        <- "Corregido en auditoría"
        df_reg_actual$Fecha_Hora_Registro[r_pos] <- df_nuevos$Fecha_Hora_Registro[i]
      } else if (df_reg_actual$Estado_Error[r_pos] != "Corregido en auditoría") {
        # Actualizar detalle solo si aún no había sido corregido
        df_reg_actual$Detalle_Error_Original[r_pos] <- df_nuevos$Detalle_Error_Original[i]
      }
    }
  }
  
  if (any(es_nuevo)) {
    df_reg_actual <- bind_rows(df_reg_actual, df_nuevos[es_nuevo, , drop = FALSE])
  }
  
  if (isTRUE(guardar_disco)) guardar_registro_errores_rds(df_reg_actual)
  df_reg_actual
}

# Recalcular columnas derivadas de una tabla BD de 34 columnas tras edición de valores
recalcular_campos_derivados_bd <- function(df_bd) {
  if (is.null(df_bd) || !is.data.frame(df_bd) || nrow(df_bd) == 0) return(df_bd)
  
  num_seg <- function(cn) {
    if (cn %in% names(df_bd)) {
      v <- suppressWarnings(as.numeric(df_bd[[cn]]))
      v[is.na(v)] <- 0
      v
    } else rep(0, nrow(df_bd))
  }
  
  tot_org <- num_seg("Botones Florales") + num_seg("Flores") + num_seg("Bayas Pequeñas") +
             num_seg("Bayas Grandes Verdes") + num_seg("Fase 1") + num_seg("Fase 2") +
             num_seg("Bayas Cremas") + num_seg("Bayas Maduras") + num_seg("Bayas Cosechables")
  tot_pl  <- num_seg("Plantas Productivas") + num_seg("Plantas No Productivas")
  
  if ("TOTAL ORGANOS" %in% names(df_bd)) df_bd[["TOTAL ORGANOS"]] <- round(tot_org, 1)
  if ("Total plantas" %in% names(df_bd)) df_bd[["Total plantas"]] <- round(tot_pl, 1)
  
  if ("Muestra" %in% names(df_bd) && "Tipo de Evaluación" %in% names(df_bd)) {
    v_mues <- num_seg("Muestra")
    eval_s <- as.character(df_bd[["Tipo de Evaluación"]])
    if ("MFLORES" %in% names(df_bd)) {
      df_bd[["MFLORES"]] <- ifelse(grepl("flores", eval_s, ignore.case = TRUE), as.character(v_mues), "0")
    }
    if ("MFASES" %in% names(df_bd)) {
      df_bd[["MFASES"]]  <- ifelse(grepl("fases", eval_s, ignore.case = TRUE), as.character(v_mues), "0")
    }
  }
  
  if (all(c("Modulo", "Turno", "Valvula", "VARIEDAD", "CONCATENAR") %in% names(df_bd))) {
    df_bd[["CONCATENAR"]] <- paste0(df_bd[["Modulo"]], df_bd[["Turno"]], df_bd[["Valvula"]], df_bd[["VARIEDAD"]])
  }
  
  df_bd
}

# Estampar observación "Fuera de fecha" en las filas del lote BD que estén en datos_fuera_fecha()
marcar_fuera_fecha_en_bd <- function(df_bd, df_ff) {
  if (is.null(df_bd) || nrow(df_bd) == 0 || is.null(df_ff) || nrow(df_ff) == 0) {
    return(list(df_bd = df_bd, n_marcadas = 0L, filas_marcadas = integer(0)))
  }
  
  norm_mod <- function(x) sub("\\.0+$", "", trimws(as.character(x)))
  norm_num <- function(x) ifelse(is.na(suppressWarnings(as.numeric(x))), trimws(as.character(x)), as.character(suppressWarnings(as.numeric(x))))
  norm_lab <- function(x) ifelse(grepl("fases", as.character(x), ignore.case = TRUE), "FASES", "FLORES")
  
  f_bd   <- as.character(extraer_solo_fecha(if ("Fecha" %in% names(df_bd)) df_bd$Fecha else df_bd[[1]]))
  mod_bd <- norm_mod(df_bd$Modulo)
  tur_bd <- norm_num(df_bd$Turno)
  val_bd <- norm_num(df_bd$Valvula)
  lab_bd <- norm_lab(if ("Tipo de Evaluación" %in% names(df_bd)) df_bd$`Tipo de Evaluación` else df_bd$Evaluación)
  key_bd <- paste(f_bd, mod_bd, tur_bd, val_bd, lab_bd, sep = "|")
  
  f_ff   <- as.character(extraer_solo_fecha(df_ff$`Fecha Evaluación`))
  mod_ff <- norm_mod(df_ff$Módulo)
  tur_ff <- norm_num(df_ff$Turno)
  val_ff <- norm_num(df_ff$Válvula)
  lab_ff <- norm_lab(df_ff$Labor)
  keys_ff <- unique(paste(f_ff, mod_ff, tur_ff, val_ff, lab_ff, sep = "|"))
  
  idx_ff <- which(key_bd %in% keys_ff)
  if (length(idx_ff) > 0) {
    if (!("Observación" %in% names(df_bd))) df_bd$`Observación` <- NA_character_
    obs_cur <- trimws(as.character(df_bd$`Observación`[idx_ff]))
    obs_cur[is.na(obs_cur) | obs_cur == "NA"] <- ""
    nueva_obs <- ifelse(
      !nzchar(obs_cur),
      "Fuera de fecha",
      ifelse(grepl("fuera de fecha", obs_cur, ignore.case = TRUE), obs_cur, paste0(obs_cur, " | Fuera de fecha"))
    )
    df_bd$`Observación`[idx_ff] <- nueva_obs
  }
  
  list(df_bd = df_bd, n_marcadas = length(idx_ff), filas_marcadas = idx_ff)
}

# Capturar en un solo paso todos los errores originales de un lote BD (Fuera de Fecha, Digitación, Mala Evaluación, Duplicidad, No Programados)
capturar_errores_originales_lote <- function(df_bd, prog_data = NULL, df_ff = NULL, df_hist = NULL, umbral_mala_eval = 30) {
  if (is.null(df_bd) || nrow(df_bd) == 0) return(crear_registro_errores_vacio())
  ahora_txt <- format(lubridate::now(tzone = "America/Lima"), "%Y-%m-%d %H:%M:%S")
  lista_err <- list()
  
  # 1. Fuera de Fecha
  if (!is.null(df_ff) && is.data.frame(df_ff) && nrow(df_ff) > 0) {
    f_d <- extraer_solo_fecha(df_ff$`Fecha Evaluación`)
    sem_n <- as.integer(lubridate::isoweek(f_d))
    dni_c <- as.character(as.integer(suppressWarnings(as.numeric(df_ff$`DNI Responsable`))))
    lista_err[[length(lista_err) + 1]] <- tibble(
      ID_Error               = generar_id_error_unico(sem_n, df_ff$Módulo, df_ff$Turno, df_ff$Válvula, NA, df_ff$Labor, dni_c, "Fuera de Fecha"),
      Fecha_Hora_Registro    = ahora_txt,
      Semana_Num             = sem_n,
      Semana                 = paste0("Sem ", sem_n),
      Fecha                  = ifelse(!is.na(f_d), format(f_d, "%Y-%m-%d"), as.character(df_ff$`Fecha Evaluación`)),
      DNI                    = ifelse(is.na(dni_c), as.character(df_ff$`DNI Responsable`), dni_c),
      Nombres                = as.character(df_ff$`Responsable (Evaluador)`),
      Modulo                 = as.character(df_ff$Módulo),
      Turno                  = suppressWarnings(as.numeric(df_ff$Turno)),
      Valvula                = suppressWarnings(as.numeric(df_ff$Válvula)),
      VARIEDAD               = as.character(df_ff$Variedad),
      Punto                  = NA_integer_,
      Labor                  = as.character(df_ff$Labor),
      Categoria_Error        = "Fuera de Fecha",
      Severidad              = "Media",
      Detalle_Error_Original = paste0(df_ff$`Motivo Fuera de Fecha`, " (Subida: ", df_ff$`Fecha y Hora Subida`, ")"),
      Valores_Originales     = paste0("Subida: ", df_ff$`Fecha y Hora Subida`, " | Límite: ", df_ff$`Límite Subida`),
      Valores_Corregidos     = "Consolidado con observación",
      Observacion_Datos      = "Fuera de fecha",
      Estado_Error           = "Registrado al consolidar"
    )
  }
  
  # 2. Errores de Digitación (Flores y Fases)
  for (tipo in c("Flores", "Fases")) {
    lab_full <- if (tipo == "Flores") "Conteo de Flores" else "Conteo de Fases"
    df_dig <- tryCatch(identificar_errores_digitacion(df_bd, tipo, df_hist = df_hist), error = function(e) tibble())
    if (nrow(df_dig) > 0) {
      f_d <- extraer_solo_fecha(df_dig$Fecha)
      sem_n <- as.integer(lubridate::isoweek(f_d))
      dni_c <- as.character(as.integer(suppressWarnings(as.numeric(df_dig$DNI))))
      vals_orig <- vapply(seq_len(nrow(df_dig)), function(i) resumir_valores_organos_fila(df_dig[i, , drop = FALSE], es_flores = (tipo == "Flores")), character(1))
      lista_err[[length(lista_err) + 1]] <- tibble(
        ID_Error               = generar_id_error_unico(sem_n, df_dig$Modulo, df_dig$Turno, df_dig$Valvula, df_dig$Punto, lab_full, dni_c, "Error de Digitación"),
        Fecha_Hora_Registro    = ahora_txt,
        Semana_Num             = sem_n,
        Semana                 = paste0("Sem ", sem_n),
        Fecha                  = ifelse(!is.na(f_d), format(f_d, "%Y-%m-%d"), as.character(df_dig$Fecha)),
        DNI                    = ifelse(is.na(dni_c), as.character(df_dig$DNI), dni_c),
        Nombres                = as.character(df_dig$Nombres),
        Modulo                 = as.character(df_dig$Modulo),
        Turno                  = suppressWarnings(as.numeric(df_dig$Turno)),
        Valvula                = suppressWarnings(as.numeric(df_dig$Valvula)),
        VARIEDAD               = as.character(df_dig$VARIEDAD),
        Punto                  = suppressWarnings(as.integer(df_dig$Punto)),
        Labor                  = lab_full,
        Categoria_Error        = "Error de Digitación",
        Severidad              = as.character(df_dig$Severidad),
        Detalle_Error_Original = as.character(df_dig$`Tipo de Inconsistencia`),
        Valores_Originales     = vals_orig,
        Valores_Corregidos     = "Pendiente de corrección",
        Observacion_Datos      = ifelse(!is.na(df_dig$Observación) & nzchar(as.character(df_dig$Observación)), as.character(df_dig$Observación), "Error de digitación"),
        Estado_Error           = "Detectado al consolidar"
      )
    }
    
    # 3. Mala Evaluación (Agrupado M-T-V vs Histórico)
    df_mala <- tryCatch(identificar_mala_evaluacion(df_bd, tipo, df_hist = df_hist, umbral_pct = umbral_mala_eval), error = function(e) tibble())
    if (nrow(df_mala) > 0) {
      sem_n <- suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(df_mala$Semana))))
      lista_err[[length(lista_err) + 1]] <- tibble(
        ID_Error               = generar_id_error_unico(sem_n, df_mala$Modulo, df_mala$Turno, df_mala$Valvula, NA, lab_full, df_mala$DNI, "Mala Evaluación"),
        Fecha_Hora_Registro    = ahora_txt,
        Semana_Num             = sem_n,
        Semana                 = as.character(df_mala$Semana),
        Fecha                  = as.character(df_mala$Fecha),
        DNI                    = as.character(df_mala$DNI),
        Nombres                = as.character(df_mala$Nombres),
        Modulo                 = as.character(df_mala$Modulo),
        Turno                  = suppressWarnings(as.numeric(df_mala$Turno)),
        Valvula                = suppressWarnings(as.numeric(df_mala$Valvula)),
        VARIEDAD               = as.character(df_mala$VARIEDAD),
        Punto                  = NA_integer_,
        Labor                  = lab_full,
        Categoria_Error        = "Mala Evaluación",
        Severidad              = as.character(df_mala$Severidad),
        Detalle_Error_Original = as.character(df_mala$Observación),
        Valores_Originales     = sprintf("Prom. Actual: %s órg. vs Anterior (%s): %s órg. (Δ %s%%)", df_mala$`Prom. Actual`, df_mala$`Sem. Ant.`, df_mala$`Prom. Anterior`, df_mala$`Δ Máx (%)`),
        Valores_Corregidos     = "Pendiente de corrección",
        Observacion_Datos      = "Mala evaluación",
        Estado_Error           = "Detectado al consolidar"
      )
    }
    
    # 4. Duplicidad
    df_dup <- tryCatch(identificar_duplicados_evaluacion(df_bd, tipo, prog_data), error = function(e) tibble())
    if (nrow(df_dup) > 0) {
      f_d <- extraer_solo_fecha(df_dup$Fecha)
      sem_n <- as.integer(lubridate::isoweek(f_d))
      dni_c <- as.character(as.integer(suppressWarnings(as.numeric(df_dup$DNI))))
      vals_orig <- vapply(seq_len(nrow(df_dup)), function(i) resumir_valores_organos_fila(df_dup[i, , drop = FALSE], es_flores = (tipo == "Flores")), character(1))
      lista_err[[length(lista_err) + 1]] <- tibble(
        ID_Error               = generar_id_error_unico(sem_n, df_dup$Modulo, df_dup$Turno, df_dup$Valvula, df_dup$Punto, lab_full, dni_c, "Duplicidad"),
        Fecha_Hora_Registro    = ahora_txt,
        Semana_Num             = sem_n,
        Semana                 = paste0("Sem ", sem_n),
        Fecha                  = ifelse(!is.na(f_d), format(f_d, "%Y-%m-%d"), as.character(df_dup$Fecha)),
        DNI                    = ifelse(is.na(dni_c), as.character(df_dup$DNI), dni_c),
        Nombres                = as.character(df_dup$Nombres),
        Modulo                 = as.character(df_dup$Modulo),
        Turno                  = suppressWarnings(as.numeric(df_dup$Turno)),
        Valvula                = suppressWarnings(as.numeric(df_dup$Valvula)),
        VARIEDAD               = as.character(df_dup$VARIEDAD),
        Punto                  = suppressWarnings(as.integer(df_dup$Punto)),
        Labor                  = lab_full,
        Categoria_Error        = "Duplicidad",
        Severidad              = as.character(df_dup$Severidad),
        Detalle_Error_Original = as.character(df_dup$`Dictamen Duplicidad`),
        Valores_Originales     = vals_orig,
        Valores_Corregidos     = "Pendiente de corrección",
        Observacion_Datos      = "Duplicidad",
        Estado_Error           = "Detectado al consolidar"
      )
    }
    
    # Nota: Los evaluadores no asignados se registran en Fase 1 bajo "Mala Programación (Líder)"
    # para evitar duplicarlos aquí como "No Programado / Muestra".
  }
  
  if (length(lista_err) == 0) return(crear_registro_errores_vacio())
  bind_rows(lista_err) %>% distinct(ID_Error, .keep_all = TRUE)
}

# 5. Resumen Integral de Incidencias por Evaluador (alimentado del Registro de Errores Originales + errores vivos)
generar_resumen_evaluadores_integral <- function(df_bd, prog_data, df_dig = NULL, df_mala_eval = NULL, df_dup = NULL, df_noprog = NULL, df_ff = NULL, df_reg_errores = NULL) {
  if ((is.null(df_bd) || nrow(df_bd) == 0) && (is.null(df_reg_errores) || nrow(df_reg_errores) == 0)) return(tibble())
  
  evals_list <- list()
  if (!is.null(df_bd) && nrow(df_bd) > 0) {
    col_dni <- names(df_bd)[grepl("^dni", names(df_bd), ignore.case = TRUE)][1]
    col_nom <- names(df_bd)[grepl("^nom", names(df_bd), ignore.case = TRUE)][1]
    evals_list[[length(evals_list) + 1]] <- df_bd %>%
      mutate(
        DNI = as.character(as.integer(suppressWarnings(as.numeric(.data[[col_dni]])))),
        `Responsable` = trimws(as.character(.data[[col_nom]]))
      ) %>%
      filter(!is.na(DNI) & nzchar(DNI)) %>%
      distinct(DNI, `Responsable`)
  }
  if (!is.null(df_reg_errores) && is.data.frame(df_reg_errores) && nrow(df_reg_errores) > 0) {
    # Expandir DNIs múltiples (ej. "12345678 / 87654321" en Mala Evaluación)
    for (i in seq_len(nrow(df_reg_errores))) {
      d_parts <- trimws(unlist(strsplit(as.character(df_reg_errores$DNI[i]), "/")))
      n_parts <- trimws(unlist(strsplit(as.character(df_reg_errores$Nombres[i]), "/")))
      for (k in seq_along(d_parts)) {
        d_clean <- as.character(as.integer(suppressWarnings(as.numeric(d_parts[k]))))
        n_clean <- if (length(n_parts) >= k) n_parts[k] else n_parts[1]
        if (!is.na(d_clean) && nzchar(d_clean)) {
          evals_list[[length(evals_list) + 1]] <- tibble(DNI = d_clean, Responsable = coalesce(n_clean, d_clean))
        }
      }
    }
  }
  
  if (length(evals_list) == 0) return(tibble())
  evals_base <- bind_rows(evals_list) %>%
    filter(!is.na(DNI) & nzchar(DNI)) %>%
    distinct(DNI, .keep_all = TRUE)
  
  # Cruzar equipo y líder desde programación si está disponible
  if (!is.null(prog_data) && nrow(prog_data) > 0) {
    p_meta <- prog_data %>%
      filter(!is.na(DNI_o_Codigo)) %>%
      mutate(
        DNI_p = as.character(as.integer(suppressWarnings(as.numeric(DNI_o_Codigo)))),
        Equipo_p = coalesce(Equipo, "No"),
        Lider_p = coalesce(Lider_Modulo, "Sin líder")
      ) %>%
      filter(!is.na(DNI_p), DNI_p != "") %>%
      group_by(DNI_p) %>%
      summarise(
        Equipo_p = if (any(grepl("si", Equipo_p, ignore.case = TRUE))) "Si" else "No",
        Lider_p = {
          lids <- unique(na.omit(Lider_p[Lider_p != "Sin líder" & Lider_p != ""]))
          if (length(lids) > 0) paste(lids, collapse = " / ") else "Sin líder"
        },
        .groups = "drop"
      )
    
    evals_base <- evals_base %>%
      left_join(p_meta, by = c("DNI" = "DNI_p")) %>%
      mutate(
        Equipo = coalesce(Equipo_p, "No"),
        `Líder Módulo` = coalesce(Lider_p, "No asignado")
      ) %>%
      select(-Equipo_p, -Lider_p)
  } else {
    evals_base$Equipo <- "No"
    evals_base$`Líder Módulo` <- "No asignado"
  }
  
  # Unificar errores vivos actuales con el Registro de Errores Originales (deduplicados por ID_Error)
  err_vivos <- capturar_errores_originales_lote(df_bd, prog_data = prog_data, df_ff = df_ff)
  pool_err <- if (!is.null(df_reg_errores) && is.data.frame(df_reg_errores) && nrow(df_reg_errores) > 0) {
    bind_rows(df_reg_errores, err_vivos) %>% distinct(ID_Error, .keep_all = TRUE)
  } else {
    err_vivos
  }
  
  # Expandir filas con múltiples DNIs (Mala Evaluación) para atribuir cada incidencia a su evaluador
  expandir_dnis_pool <- function(df_sub) {
    if (is.null(df_sub) || nrow(df_sub) == 0) return(tibble(DNI_e = character(0), Estado_Error = character(0)))
    out_l <- lapply(seq_len(nrow(df_sub)), function(i) {
      parts <- trimws(unlist(strsplit(as.character(df_sub$DNI[i]), "/")))
      parts <- as.character(as.integer(suppressWarnings(as.numeric(parts))))
      parts <- unique(parts[!is.na(parts) & nzchar(parts)])
      if (length(parts) == 0) return(NULL)
      tibble(DNI_e = parts, Estado_Error = as.character(df_sub$Estado_Error[i]))
    })
    bind_rows(out_l)
  }
  
  contar_cat <- function(cat_name, col_out) {
    sub <- if (nrow(pool_err) > 0) {
      if (grepl("No Programado", cat_name, ignore.case = TRUE)) {
        pool_err %>% filter(grepl("^No Programado", Categoria_Error, ignore.case = TRUE))
      } else {
        pool_err %>% filter(Categoria_Error == cat_name)
      }
    } else tibble()
    exp_d <- expandir_dnis_pool(sub)
    if (nrow(exp_d) == 0) {
      res_c <- tibble(DNI_e = character(0), n = integer(0))
    } else {
      res_c <- exp_d %>% count(DNI_e, name = "n")
    }
    names(res_c)[2] <- col_out
    res_c
  }
  
  c_dig    <- contar_cat("Error de Digitación", "Errores Digitación")
  c_mala   <- contar_cat("Mala Evaluación", "Mala Evaluación")
  c_dup    <- contar_cat("Duplicidad", "Duplicidades")
  c_noprog <- contar_cat("No Programado / Muestra", "No Programados / Muestra")
  c_ff     <- contar_cat("Fuera de Fecha", "Fuera de Fecha")
  
  exp_all <- expandir_dnis_pool(pool_err)
  c_corr <- if (nrow(exp_all) > 0) {
    exp_all %>%
      filter(Estado_Error == "Corregido en auditoría") %>%
      count(DNI_e, name = "Corregidos en Datos")
  } else {
    tibble(DNI_e = character(0), `Corregidos en Datos` = integer(0))
  }
  
  resumen <- evals_base %>%
    left_join(c_dig, by = c("DNI" = "DNI_e")) %>%
    left_join(c_mala, by = c("DNI" = "DNI_e")) %>%
    left_join(c_dup, by = c("DNI" = "DNI_e")) %>%
    left_join(c_noprog, by = c("DNI" = "DNI_e")) %>%
    left_join(c_ff, by = c("DNI" = "DNI_e")) %>%
    left_join(c_corr, by = c("DNI" = "DNI_e")) %>%
    mutate(
      `Errores Digitación` = coalesce(as.integer(`Errores Digitación`), 0L),
      `Mala Evaluación` = coalesce(as.integer(`Mala Evaluación`), 0L),
      `Duplicidades` = coalesce(as.integer(`Duplicidades`), 0L),
      `No Programados / Muestra` = coalesce(as.integer(`No Programados / Muestra`), 0L),
      `Fuera de Fecha` = coalesce(as.integer(`Fuera de Fecha`), 0L),
      `Corregidos en Datos` = coalesce(as.integer(`Corregidos en Datos`), 0L),
      `Total Incidencias` = `Errores Digitación` + `Mala Evaluación` + `Duplicidades` + `No Programados / Muestra` + `Fuera de Fecha`,
      `Nivel de Incidencia` = case_when(
        `Total Incidencias` >= 10 ~ "Crítico",
        `Total Incidencias` >= 5  ~ "Alto",
        `Total Incidencias` >= 1  ~ "Medio",
        TRUE ~ "Sin errores"
      )
    ) %>%
    arrange(desc(`Total Incidencias`), Responsable)
  
  resumen
}

# 6. Validación Pre-Consolidación (Regla ACP antes de pasar a Fase 2):
#    - Solo se permite consolidar si hay programados y ejecutados en la semana
#    - 0 Faltantes / Incompletos (respetando corte horario ACP: días anteriores vencidos; hoy solo si ya pasaron 5:30 PM Con Equipo / 6:30 PM Sin Equipo)
#    - 0 Sobrantes (ninguna válvula programada hasta hoy con más registros que los puntos programados, incluye puntos repetidos)
#    - 0 Ubicación / Variedad inválida (cruce contra catálogo de mapa valvulas_normalizadas.rds + programación)
#    - 0 Ejecutados sin programación (válvula/variedad no programada, evaluada por persona distinta a la programada o reevaluada en otro día cuando ya fue ejecutada)
#    - 0 Ejecutados de días posteriores a hoy (ej. si hoy es jueves, datos de viernes son error)
#    - Si se pasa `fechas_lote_filtro`, audita específicamente el archivo subido (conservando el cruce con `df_hist_bd` para sobrantes y reevaluaciones)
validar_pre_consolidacion_acp <- function(df_c, df_prog_all, sem_eval = NULL, ahora_ref = NULL,
                                          df_hist_bd = NULL, df_mapa_valvulas = NULL, fechas_lote_filtro = NULL) {
  ahora_lima <- if (!is.null(ahora_ref)) ahora_ref else lubridate::now(tzone = "America/Lima")
  hoy_lima   <- as.Date(ahora_lima, tz = "America/Lima")
  sem_hoy    <- as.integer(lubridate::isoweek(hoy_lima))
  wday_hoy   <- as.integer(lubridate::wday(hoy_lima, week_start = 1))
  hora_min   <- as.integer(lubridate::hour(ahora_lima)) * 60L + as.integer(lubridate::minute(ahora_lima))
  dias_esp   <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
  dia_hoy_lbl <- dias_esp[pmin(pmax(wday_hoy, 1L), 7L)]
  dia_ayer_lbl <- if (wday_hoy > 1L) dias_esp[wday_hoy - 1L] else "Semana anterior"
  
  if (is.null(sem_eval) || is.na(sem_eval)) sem_eval <- sem_hoy
  sem_eval <- as.integer(sem_eval)
  
  corte_txt <- if (sem_eval < sem_hoy) {
    sprintf("Semana %d cerrada (toda la semana exigible)", sem_eval)
  } else if (hora_min >= (18L * 60L + 30L)) {
    sprintf("Hasta hoy %s (5:30 PM y 6:30 PM vencidos)", dia_hoy_lbl)
  } else if (hora_min >= (17L * 60L + 30L)) {
    sprintf("Hasta ayer %s + hoy %s Con Equipo (5:30 PM vencido · Sin Equipo vence 6:30 PM)", dia_ayer_lbl, dia_hoy_lbl)
  } else {
    sprintf("Hasta ayer %s (hoy %s aún no vence: 5:30 PM Con Equipo / 6:30 PM Sin Equipo)", dia_ayer_lbl, tolower(dia_hoy_lbl))
  }
  
  empty_res <- list(
    es_valido               = FALSE,
    sem_eval                = sem_eval,
    hoy_txt                 = paste0(dia_hoy_lbl, " ", format(hoy_lima, "%d/%m/%Y")),
    corte_txt               = corte_txt,
    n_ejecutados            = 0L,
    n_programados_hasta_hoy = 0L,
    n_faltantes             = 0L,
    n_sobrantes             = 0L,
    n_no_programados        = 0L,
    n_eval_no_asignado      = 0L,
    n_futuros               = 0L,
    df_faltantes            = tibble(),
    df_sobrantes            = tibble(),
    df_no_programados       = tibble(),
    df_eval_no_asignado     = tibble(),
    df_futuros              = tibble()
  )
  
  if (is.null(df_c) || nrow(df_c) == 0 || is.null(df_prog_all) || nrow(df_prog_all) == 0) {
    return(empty_res)
  }
  
  nms_c    <- names(df_c)
  col_fev  <- if ("Fecha" %in% nms_c) "Fecha" else if ("Fecha de Evaluación" %in% nms_c) "Fecha de Evaluación" else nms_c[grepl("^fecha.*eval|^fecha$", nms_c, ignore.case = TRUE)][1]
  col_freg <- if ("Fecha de Registro" %in% nms_c) "Fecha de Registro" else if ("Evaluación Fecha" %in% nms_c) "Evaluación Fecha" else nms_c[grepl("^fecha.*reg", nms_c, ignore.case = TRUE)][1]
  col_fsub <- if ("Fecha de Subida" %in% nms_c) "Fecha de Subida" else if ("Fecha Subida" %in% nms_c) "Fecha Subida" else nms_c[grepl("^fecha.*sub", nms_c, ignore.case = TRUE)][1]
  col_mod  <- nms_c[grepl("^modul", nms_c, ignore.case = TRUE)][1]
  col_tur  <- nms_c[grepl("^turno", nms_c, ignore.case = TRUE)][1]
  col_val  <- nms_c[grepl("^valv", nms_c, ignore.case = TRUE)][1]
  col_var  <- nms_c[grepl("^varie", nms_c, ignore.case = TRUE)][1]
  col_pto  <- nms_c[grepl("^punto", nms_c, ignore.case = TRUE)][1]
  col_lab  <- nms_c[grepl("^tipo.*eval|^evalua|^labor", nms_c, ignore.case = TRUE) & !grepl("fecha", nms_c, ignore.case = TRUE)][1]
  col_dni  <- nms_c[grepl("^dni", nms_c, ignore.case = TRUE)][1]
  col_nom  <- nms_c[grepl("^nom", nms_c, ignore.case = TRUE)][1]
  
  f_eval_d <- if (!is.na(col_fev)) extraer_solo_fecha(df_c[[col_fev]]) else rep(as.Date(NA), nrow(df_c))
  sem_c <- if ("Semana_Num" %in% nms_c) {
    suppressWarnings(as.integer(df_c[["Semana_Num"]]))
  } else if ("Semana" %in% nms_c) {
    suppressWarnings(as.integer(gsub("[^0-9]+", "", as.character(df_c[["Semana"]]))))
  } else {
    suppressWarnings(as.integer(lubridate::isoweek(f_eval_d)))
  }
  sem_c <- ifelse(is.na(sem_c) & !is.na(f_eval_d), as.integer(lubridate::isoweek(f_eval_d)), sem_c)
  
  lab_raw <- if (!is.na(col_lab)) tolower(trimws(as.character(df_c[[col_lab]]))) else rep("", nrow(df_c))
  lab_std <- dplyr::case_when(
    grepl("fases", lab_raw)  ~ "Conteo de Fases",
    grepl("flores", lab_raw) ~ "Conteo de Flores",
    TRUE ~ trimws(as.character(df_c[[col_lab]]))
  )
  
  es_vacio_txt <- function(v) {
    s <- trimws(as.character(v))
    is.na(s) | !nzchar(s) | toupper(s) %in% c("NA", "NAN", "NULL", "-")
  }
  has_freg_col <- !is.na(col_freg) && col_freg %in% nms_c
  has_fsub_col <- !is.na(col_fsub) && col_fsub %in% nms_c
  sin_freg_vec <- if (has_freg_col) es_vacio_txt(df_c[[col_freg]]) else rep(FALSE, nrow(df_c))
  sin_fsub_vec <- if (has_fsub_col) es_vacio_txt(df_c[[col_fsub]]) else rep(FALSE, nrow(df_c))
  
  df_c_prep <- tibble(
    .row_idx = seq_len(nrow(df_c)),
    .sem     = sem_c,
    .f_d     = f_eval_d,
    .f_txt   = ifelse(!is.na(f_eval_d), format(f_eval_d, "%d/%m/%Y"), as.character(df_c[[col_fev]])),
    .sin_reg = sin_freg_vec,
    .sin_sub = sin_fsub_vec,
    .mod     = sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(df_c[[col_mod]], df_c[[col_tur]], es_camp_2026 = TRUE)))),
    .tur     = suppressWarnings(as.numeric(df_c[[col_tur]])),
    .val     = suppressWarnings(as.numeric(df_c[[col_val]])),
    .var     = if (!is.na(col_var)) toupper(trimws(as.character(df_c[[col_var]]))) else "",
    .pto     = if (!is.na(col_pto)) suppressWarnings(as.integer(df_c[[col_pto]])) else 1L,
    .lab     = lab_std,
    .dni     = if (!is.na(col_dni)) as.character(as.integer(suppressWarnings(as.numeric(df_c[[col_dni]])))) else "",
    .nom     = if (!is.na(col_nom)) trimws(as.character(df_c[[col_nom]])) else ""
  ) %>%
    filter(.sem == sem_eval, .lab %in% c("Conteo de Flores", "Conteo de Fases"))
  
  if (nrow(df_c_prep) == 0) return(empty_res)
  
  # Programación de la semana evaluada
  df_p_sem <- df_prog_all %>%
    filter(Semana_Num == sem_eval, Labor %in% c("Conteo de Flores", "Conteo de Fases")) %>%
    mutate(
      .mod_p   = sub("\\.0+$", "", trimws(as.character(Modulo))),
      .tur_p   = suppressWarnings(as.numeric(Turno)),
      .val_p   = suppressWarnings(as.numeric(Valvula)),
      .var_p   = toupper(trimws(as.character(Variedad))),
      .lab_p   = as.character(Labor),
      .dia_p   = as.character(Dia_Programado),
      .wday_p  = map_dia_a_num(Dia_Programado),
      .f_prog  = as.Date(Fecha_Programada),
      .dni_p   = trimws(as.character(DNI_o_Codigo)),
      .trab_p  = trimws(as.character(Trabajador)),
      .lider_p = coalesce(as.character(Lider_Modulo), "No asignado"),
      .pts_p   = if ("Puntos_Programados" %in% names(df_prog_all)) coalesce(as.integer(Puntos_Programados), 2L) else 2L,
      .m_txt_p = if ("Muestra_Programada" %in% names(df_prog_all)) coalesce(as.character(Muestra_Programada), paste0(.pts_p, " pts")) else paste0(.pts_p, " pts"),
      .tiene_eq_p = if ("Tiene_Equipo" %in% names(df_prog_all)) {
        coalesce(as.logical(Tiene_Equipo), FALSE)
      } else if ("Equipo" %in% names(df_prog_all)) {
        tolower(trimws(as.character(Equipo))) %in% c("si", "sí", "true", "1")
      } else {
        FALSE
      }
    )
  
  if (nrow(df_p_sem) == 0) return(empty_res)
  
  norm_dni_str <- function(x) {
    s <- trimws(as.character(x))
    s <- sub("\\.0+$", "", s)
    s <- sub("^0+", "", s)
    ifelse(is.na(s) | s %in% c("", "NA", "NaN"), "", s)
  }
  
  # Programación agrupada por válvula/variedad/labor en la semana (día mínimo y responsables programados)
  prog_lookup <- df_p_sem %>%
    mutate(.dni_p_norm = norm_dni_str(.dni_p)) %>%
    arrange(.f_prog, .wday_p) %>%
    group_by(.mod_p, .tur_p, .val_p, .var_p, .lab_p) %>%
    summarise(
      .dia_prog_min   = first(.dia_p),
      .wday_prog_min  = min(.wday_p, na.rm = TRUE),
      .f_prog_min     = min(.f_prog, na.rm = TRUE),
      .trab_prog      = paste(unique(na.omit(.trab_p[nzchar(.trab_p)])), collapse = " / "),
      .dni_prog       = first(.dni_p[nzchar(.dni_p)]),
      .dnis_prog_norm = paste(unique(.dni_p_norm[nzchar(.dni_p_norm)]), collapse = "|"),
      .lider_prog     = first(.lider_p),
      .groups         = "drop"
    )
  
  # Detectar válvulas/variedades/labores que YA fueron ejecutadas en su día programado (en el lote actual o en el histórico consolidado de la misma semana)
  ejec_lote_dia <- df_c_prep %>%
    transmute(.mod, .tur, .val, .var, .lab, .f_e = .f_d, .pto = .pto, .nom = .nom, .dni = .dni)
  
  ejec_hist_dia <- tibble(.mod = character(0), .tur = numeric(0), .val = numeric(0), .var = character(0), .lab = character(0),
                          .f_e = as.Date(character(0)), .pto = integer(0), .nom = character(0), .dni = character(0))
  if (!is.null(df_hist_bd) && is.data.frame(df_hist_bd) && nrow(df_hist_bd) > 0) {
    nms_h <- names(df_hist_bd)
    h_fev <- if ("Fecha" %in% nms_h) "Fecha" else if ("Fecha de Evaluación" %in% nms_h) "Fecha de Evaluación" else nms_h[grepl("^fecha.*eval|^fecha$", nms_h, ignore.case = TRUE)][1]
    h_mod <- nms_h[grepl("^modul", nms_h, ignore.case = TRUE)][1]
    h_tur <- nms_h[grepl("^turno", nms_h, ignore.case = TRUE)][1]
    h_val <- nms_h[grepl("^valv", nms_h, ignore.case = TRUE)][1]
    h_var <- nms_h[grepl("^varie", nms_h, ignore.case = TRUE)][1]
    h_pto <- nms_h[grepl("^punto", nms_h, ignore.case = TRUE)][1]
    h_dni <- nms_h[grepl("^dni", nms_h, ignore.case = TRUE)][1]
    h_nom <- nms_h[grepl("^nom", nms_h, ignore.case = TRUE)][1]
    h_lab <- nms_h[grepl("^tipo.*eval|^evalua|^labor", nms_h, ignore.case = TRUE) & !grepl("fecha", nms_h, ignore.case = TRUE)][1]
    if (!is.na(h_fev) && !is.na(h_mod) && !is.na(h_tur) && !is.na(h_val) && !is.na(h_lab)) {
      hf_d <- extraer_solo_fecha(df_hist_bd[[h_fev]])
      h_sem <- if ("Semana_Num" %in% nms_h) suppressWarnings(as.integer(df_hist_bd[["Semana_Num"]])) else suppressWarnings(as.integer(lubridate::isoweek(hf_d)))
      h_sem <- ifelse(is.na(h_sem) & !is.na(hf_d), as.integer(lubridate::isoweek(hf_d)), h_sem)
      idx_h <- which(h_sem == sem_eval & !is.na(hf_d))
      if (length(idx_h) > 0) {
        h_lab_raw <- tolower(trimws(as.character(df_hist_bd[[h_lab]][idx_h])))
        h_lab_std <- dplyr::case_when(
          grepl("fases", h_lab_raw)  ~ "Conteo de Fases",
          grepl("flores", h_lab_raw) ~ "Conteo de Flores",
          TRUE ~ trimws(as.character(df_hist_bd[[h_lab]][idx_h]))
        )
        ejec_hist_dia <- tibble(
          .mod = sub("\\.0+$", "", trimws(as.character(normalizar_modulo_acp(df_hist_bd[[h_mod]][idx_h], df_hist_bd[[h_tur]][idx_h], es_camp_2026 = TRUE)))),
          .tur = suppressWarnings(as.numeric(df_hist_bd[[h_tur]][idx_h])),
          .val = suppressWarnings(as.numeric(df_hist_bd[[h_val]][idx_h])),
          .var = if (!is.na(h_var)) toupper(trimws(as.character(df_hist_bd[[h_var]][idx_h]))) else "",
          .lab = h_lab_std,
          .f_e = hf_d[idx_h],
          .pto = if (!is.na(h_pto)) suppressWarnings(as.integer(df_hist_bd[[h_pto]][idx_h])) else 1L,
          .nom = if (!is.na(h_nom)) trimws(as.character(df_hist_bd[[h_nom]][idx_h])) else "",
          .dni = if (!is.na(h_dni)) norm_dni_str(df_hist_bd[[h_dni]][idx_h]) else ""
        ) %>% filter(.lab %in% c("Conteo de Flores", "Conteo de Fases"))
      }
    }
  }
  
  # Catálogo maestro de Ubicación y Variedad (valvulas_normalizadas.rds + Programación de la semana)
  norm_var_clave <- function(x) gsub("[^A-Z0-9]+", "", sub("\\s*\\(.*\\)$", "", toupper(trimws(as.character(x)))))
  norm_mod_base  <- function(x) sub("\\..*$", "", trimws(as.character(x)))
  
  cat_prog_v <- df_p_sem %>%
    transmute(
      .mod_b   = norm_mod_base(.mod_p),
      .tur_c   = suppressWarnings(as.integer(.tur_p)),
      .val_c   = suppressWarnings(as.integer(.val_p)),
      .var_lbl = toupper(trimws(.var_p)),
      .var_k   = norm_var_clave(.var_p)
    ) %>% distinct()
  
  cat_map_v <- tibble(.mod_b = character(0), .tur_c = integer(0), .val_c = integer(0), .var_lbl = character(0), .var_k = character(0))
  if (!is.null(df_mapa_valvulas) && is.data.frame(df_mapa_valvulas) && nrow(df_mapa_valvulas) > 0) {
    nms_m <- names(df_mapa_valvulas)
    m_mod <- if ("Módulo" %in% nms_m) "Módulo" else if ("Modulo" %in% nms_m) "Modulo" else nms_m[grepl("^m[oó]dul", nms_m, ignore.case = TRUE)][1]
    m_tur <- nms_m[grepl("^turno", nms_m, ignore.case = TRUE)][1]
    m_val <- if ("Válvula" %in% nms_m) "Válvula" else if ("Valvula" %in% nms_m) "Valvula" else nms_m[grepl("^v[aá]lv", nms_m, ignore.case = TRUE)][1]
    m_var <- nms_m[grepl("^varie", nms_m, ignore.case = TRUE)][1]
    if (!is.na(m_mod) && !is.na(m_tur) && !is.na(m_val) && !is.na(m_var)) {
      cat_map_v <- df_mapa_valvulas %>%
        transmute(
          .mod_b   = norm_mod_base(.data[[m_mod]]),
          .tur_c   = suppressWarnings(as.integer(as.numeric(.data[[m_tur]]))),
          .val_c   = suppressWarnings(as.integer(as.numeric(.data[[m_val]]))),
          .var_lbl = toupper(trimws(as.character(.data[[m_var]]))),
          .var_k   = norm_var_clave(.data[[m_var]])
        ) %>%
        filter(!is.na(.tur_c), !is.na(.val_c), nzchar(.mod_b)) %>%
        distinct()
    }
  }
  
  cat_valv_ref <- bind_rows(cat_map_v, cat_prog_v) %>% distinct(.mod_b, .tur_c, .val_c, .var_k, .keep_all = TRUE)
  
  cat_mtv_vars <- cat_valv_ref %>%
    group_by(.mod_b, .tur_c, .val_c) %>%
    summarise(
      .vars_ok_k   = paste(unique(.var_k[nzchar(.var_k)]), collapse = "|"),
      .vars_ok_lbl = paste(unique(.var_lbl[nzchar(.var_lbl)]), collapse = " / "),
      .groups      = "drop"
    )
  
  cat_mv_turnos <- cat_valv_ref %>%
    group_by(.mod_b, .val_c) %>%
    summarise(
      .turnos_ok = paste(sort(unique(na.omit(.tur_c))), collapse = ", "),
      .groups    = "drop"
    )
  
  fechas_f_ok <- if (!is.null(fechas_lote_filtro)) unique(na.omit(as.Date(fechas_lote_filtro))) else as.Date(character(0))
  usar_filtro_fechas <- length(fechas_f_ok) > 0
  
  # Nota: como los registros ya consolidados en RDS se omiten al subir un archivo (y las ediciones de Fase 1
  # viven solo en memoria), ejec_hist_dia conserva los registros ya consolidados de la misma fecha para que
  # cargas incrementales del mismo día (ej. mañana + tarde) no generen falsos Faltantes.
  
  claves_ejec_en_dia_prog <- bind_rows(ejec_lote_dia, ejec_hist_dia) %>%
    inner_join(
      prog_lookup %>% select(.mod_p, .tur_p, .val_p, .var_p, .lab_p, .f_prog_min),
      by = c(".mod" = ".mod_p", ".tur" = ".tur_p", ".val" = ".val_p", ".var" = ".var_p", ".lab" = ".lab_p")
    ) %>%
    filter(!is.na(.f_e) & is.finite(.f_prog_min) & .f_e == .f_prog_min) %>%
    transmute(.k = paste(.mod, .tur, .val, .var, .lab, sep = "|")) %>%
    pull(.k) %>%
    unique()
  
  cruce_c <- df_c_prep %>%
    mutate(
      .dni_norm  = norm_dni_str(.dni),
      .clave_mtv = paste(.mod, .tur, .val, .var, .lab, sep = "|"),
      .mod_b     = norm_mod_base(.mod),
      .tur_i     = suppressWarnings(as.integer(.tur)),
      .val_i     = suppressWarnings(as.integer(.val)),
      .var_k     = norm_var_clave(.var)
    ) %>%
    left_join(
      prog_lookup,
      by = c(".mod" = ".mod_p", ".tur" = ".tur_p", ".val" = ".val_p", ".var" = ".var_p", ".lab" = ".lab_p")
    ) %>%
    left_join(cat_mtv_vars, by = c(".mod_b" = ".mod_b", ".tur_i" = ".tur_c", ".val_i" = ".val_c")) %>%
    left_join(cat_mv_turnos, by = c(".mod_b" = ".mod_b", ".val_i" = ".val_c")) %>%
    mutate(
      .wday_eval = suppressWarnings(as.integer(lubridate::wday(.f_d, week_start = 1))),
      .dia_eval  = ifelse(!is.na(.wday_eval) & .wday_eval >= 1L & .wday_eval <= 7L, dias_esp[.wday_eval], ""),
      .es_futuro_fecha    = !is.na(.f_d) & (.f_d > hoy_lima),
      .es_futuro_prog     = !is.na(.trab_prog) & (
                              (is.finite(.f_prog_min) & .f_prog_min > hoy_lima) |
                              (!is.finite(.f_prog_min) & sem_eval == sem_hoy & is.finite(.wday_prog_min) & .wday_prog_min > wday_hoy)
                            ),
      .es_futuro          = .es_futuro_fecha | .es_futuro_prog,
      .es_ubic_invalida   = (nrow(cat_valv_ref) > 0) & is.na(.vars_ok_k),
      .es_var_invalida    = (nrow(cat_valv_ref) > 0) & !is.na(.vars_ok_k) & nzchar(.var_k) &
                            !mapply(function(v, vs) v %in% strsplit(vs, "\\|")[[1]], .var_k, .vars_ok_k),
      .es_no_prog_valv    = is.na(.trab_prog),
      .es_reeval_otro_dia = !is.na(.trab_prog) & !is.na(.f_d) & is.finite(.f_prog_min) & (.f_d != .f_prog_min) &
                            (.clave_mtv %in% claves_ejec_en_dia_prog),
      .es_sin_fechas_rs   = usar_filtro_fechas & (.sin_reg | .sin_sub),
      .es_no_prog_eval    = !is.na(.trab_prog) & nzchar(.dni_norm) & !is.na(.dnis_prog_norm) & nzchar(.dnis_prog_norm) &
                            !mapply(function(d, ds) d %in% strsplit(ds, "\\|")[[1]], .dni_norm, .dnis_prog_norm),
      .es_bloq_noprog     = .es_ubic_invalida | .es_var_invalida | .es_no_prog_valv | .es_reeval_otro_dia | .es_sin_fechas_rs
    )
  
  # 1. Registros de día posterior a hoy (ej. Viernes cuando hoy es Jueves)
  df_futuros <- cruce_c %>%
    filter(.es_futuro) %>%
    transmute(
      `Motivo Error` = case_when(
        .es_futuro_fecha ~ sprintf("Evaluado con fecha posterior a hoy (%s %s > Hoy %s)", .dia_eval, .f_txt, dia_hoy_lbl),
        .es_futuro_prog  ~ sprintf("Válvula programada para día posterior a hoy (%s > Hoy %s)", .dia_prog_min, dia_hoy_lbl),
        TRUE             ~ "Ejecutado posterior al día de hoy"
      ),
      `Fecha Evaluación`       = .f_txt,
      `Día Programado`         = coalesce(.dia_prog_min, "No programado"),
      Módulo                   = .mod,
      Turno                    = .tur,
      Válvula                  = .val,
      Variedad                 = .var,
      Punto                    = .pto,
      Labor                    = .lab,
      DNI                      = .dni,
      Evaluador                = .nom,
      `DNI Programado`         = coalesce(.dni_prog, "-"),
      `Responsable Programado` = coalesce(.trab_prog, "No programado")
    )
  
  # 2A. Errores BLOQUEANTES de ubicación, variedad, válvula sin programación o reevaluado en otro día
  df_no_prog <- cruce_c %>%
    filter(.es_bloq_noprog & !.es_futuro) %>%
    transmute(
      `Categoría Error` = case_when(
        .es_ubic_invalida   ~ "Ubicación Inválida",
        .es_var_invalida    ~ "Variedad Inválida",
        .es_no_prog_valv    ~ "Válvula Sin Programación",
        .es_reeval_otro_dia ~ "Reevaluado en Otro Día",
        TRUE                ~ "Sin Fecha Registro / Subida"
      ),
      `Motivo Error` = case_when(
        .es_ubic_invalida & !is.na(.turnos_ok) & nzchar(.turnos_ok) ~
          sprintf("Error de ubicación: en M%s la V%s pertenece al Turno %s (no a T%s)", .mod, .val, .turnos_ok, .tur),
        .es_ubic_invalida ~
          sprintf("Error de ubicación: M%s-T%s-V%s no existe en el mapa de campo ni en programación", .mod, .tur, .val),
        .es_var_invalida ~
          sprintf("Error de variedad: M%s-T%s-V%s corresponde a %s (se ingresó %s)", .mod, .tur, .val, .vars_ok_lbl, .var),
        .es_no_prog_valv ~
          "Válvula / variedad ejecutada sin programación en la semana",
        .es_reeval_otro_dia ~
          sprintf("Posible error de digitación: ya ejecutado el %s (%s) y registrado nuevamente el %s (%s)",
                  format(.f_prog_min, "%d/%m/%Y"), coalesce(.dia_prog_min, ""), .f_txt, .dia_eval),
        .sin_reg & .sin_sub ~
          "Registro sin Fecha de Registro ni Fecha de Subida en el archivo cargado",
        .sin_reg ~
          "Registro sin Fecha de Registro en el archivo cargado",
        TRUE ~
          "Registro sin Fecha de Subida en el archivo cargado"
      ),
      `Fecha Evaluación`       = .f_txt,
      `Día Programado`         = if_else(.es_no_prog_valv | .es_ubic_invalida | .es_var_invalida, "Sin programación", coalesce(.dia_prog_min, "Sin programación")),
      Módulo                   = .mod,
      Turno                    = .tur,
      Válvula                  = .val,
      Variedad                 = .var,
      Punto                    = .pto,
      Labor                    = .lab,
      DNI                      = .dni,
      Evaluador                = .nom,
      `DNI Programado`         = if_else(.es_no_prog_valv | .es_ubic_invalida | .es_var_invalida, "-", coalesce(.dni_prog, "-")),
      `Responsable Programado` = if_else(.es_no_prog_valv | .es_ubic_invalida | .es_var_invalida, "Sin programación", coalesce(.trab_prog, "-"))
    )
  
  # 2B. Eval. No Asignado: NO bloquea consolidación; se registra como error de Mala Programación al Líder de Módulo
  df_eval_na <- cruce_c %>%
    filter(.es_no_prog_eval & !.es_bloq_noprog & !.es_futuro) %>%
    transmute(
      `Categoría Error`        = "Mala Programación (Líder)",
      `Líder Módulo`           = coalesce(.lider_prog, "No asignado"),
      `Motivo Error`           = sprintf("Evaluador no asignado (Programado: %s · DNI %s)", coalesce(.trab_prog, "-"), coalesce(.dni_prog, "-")),
      `Fecha Evaluación`       = .f_txt,
      `Día Programado`         = coalesce(.dia_prog_min, "Sin programación"),
      Módulo                   = .mod,
      Turno                    = .tur,
      Válvula                  = .val,
      Variedad                 = .var,
      Punto                    = .pto,
      Labor                    = .lab,
      DNI                      = .dni,
      Evaluador                = .nom,
      `DNI Programado`         = coalesce(.dni_prog, "-"),
      `Responsable Programado` = coalesce(.trab_prog, "-")
    )
  
  # 3. Faltantes exigibles según corte horario ACP:
  #    - Días anteriores (< hoy): siempre exigibles
  #    - Día de hoy: solo exigible si ya pasó la hora límite (5:30 PM Con Equipo / 6:30 PM Sin Equipo)
  df_p_hasta_hoy <- if (sem_eval == sem_hoy) {
    df_p_sem %>%
      filter((!is.na(.f_prog) & .f_prog <= hoy_lima) | (is.na(.f_prog) & !is.na(.wday_p) & .wday_p <= wday_hoy))
  } else {
    df_p_sem
  }
  
  df_p_vencido <- if (sem_eval == sem_hoy) {
    df_p_sem %>%
      mutate(.pasada_lim = if_else(.tiene_eq_p, hora_min >= (17L * 60L + 30L), hora_min >= (18L * 60L + 30L))) %>%
      filter(
        (!is.na(.f_prog) & .f_prog < hoy_lima) |
        (!is.na(.f_prog) & .f_prog == hoy_lima & .pasada_lim) |
        (is.na(.f_prog) & !is.na(.wday_p) & ((.wday_p < wday_hoy) | (.wday_p == wday_hoy & .pasada_lim)))
      )
  } else {
    df_p_sem
  }
  
  # Combinar ejecuciones del lote + histórico RDS (sin duplicar claves exactas) para contar cumplimiento real y sobrantes
  ejec_all_sem <- ejec_lote_dia %>%
    mutate(.k_reg = paste(.f_e, .mod, .tur, .val, .var, .pto, .lab, norm_dni_str(.dni), sep = "___"))
  if (nrow(ejec_hist_dia) > 0) {
    ejec_h_k <- ejec_hist_dia %>%
      mutate(.k_reg = paste(.f_e, .mod, .tur, .val, .var, .pto, .lab, norm_dni_str(.dni), sep = "___"))
    ejec_all_sem <- bind_rows(ejec_all_sem, ejec_h_k[!(ejec_h_k$.k_reg %in% ejec_all_sem$.k_reg), , drop = FALSE])
  }
  
  ejec_validos <- ejec_all_sem %>%
    filter(is.na(.f_e) | .f_e <= hoy_lima) %>%
    group_by(.mod, .tur, .val, .var, .lab) %>%
    summarise(
      .n_pts         = n_distinct(.pto),
      .n_reg         = n(),
      .pts_str       = paste(sort(unique(na.omit(.pto))), collapse = ","),
      .pts_todos_str = paste(sort(na.omit(.pto)), collapse = ", "),
      .evals_reg     = paste(unique(na.omit(.nom[nzchar(.nom)])), collapse = " | "),
      .groups        = "drop"
    )
  
  # Si se filtró por fechas del archivo subido, limitar Faltantes a esas fechas
  # y Sobrantes a esas fechas O a válvulas tocadas por el archivo subido
  claves_en_lote <- unique(paste(df_c_prep$.mod, df_c_prep$.tur, df_c_prep$.val, df_c_prep$.var, df_c_prep$.lab, sep = "|"))
  
  df_p_vencido_eval <- if (usar_filtro_fechas) {
    df_p_vencido %>% filter(!is.na(.f_prog) & .f_prog %in% fechas_f_ok)
  } else {
    df_p_vencido
  }
  
  cruce_pts <- df_p_vencido_eval %>%
    distinct(.mod_p, .tur_p, .val_p, .var_p, .lab_p, .pts_p, .m_txt_p, .dni_p, .trab_p, .lider_p, .dia_p, .f_prog) %>%
    left_join(ejec_validos, by = c(".mod_p" = ".mod", ".tur_p" = ".tur", ".val_p" = ".val", ".var_p" = ".var", ".lab_p" = ".lab")) %>%
    mutate(
      .pts_esp_str = vapply(.pts_p, function(k) paste(seq_len(max(1L, k)), collapse = ","), character(1)),
      .no_ejec = is.na(.n_pts),
      .incomp  = !is.na(.n_pts) & (.n_pts < .pts_p),
      .exced   = !is.na(.n_reg) & (.n_reg > .pts_p),
      .desord  = !is.na(.n_pts) & (.n_pts == .pts_p) & (.pts_str != .pts_esp_str)
    )
  
  df_falt <- cruce_pts %>%
    filter(.no_ejec | .incomp | .desord) %>%
    mutate(
      `Tipo de Faltante` = case_when(
        .no_ejec ~ "Programado y No Ejecutado (0% Realizado)",
        .incomp  ~ paste0("Incompleto (", .n_pts, " de ", .pts_p, ifelse(.pts_p == 1L, " punto)", " puntos)")),
        .desord  ~ paste0("Puntos fuera de secuencia (", .pts_str, " vs ", .pts_esp_str, ")"),
        TRUE     ~ "Faltante"
      )
    ) %>%
    transmute(
      `Día Programado`         = .dia_p,
      `Fecha Programada`       = as.character(.f_prog),
      `DNI Responsable`        = .dni_p,
      `Responsable Programado` = .trab_p,
      `Líder Módulo`           = .lider_p,
      Módulo                   = .mod_p,
      Turno                    = .tur_p,
      Válvula                  = .val_p,
      Variedad                 = .var_p,
      `Labor Programada`       = .lab_p,
      `Muestra Programada`     = .m_txt_p,
      `Tipo de Faltante`       = `Tipo de Faltante`,
      `Puntos Ejecutados`      = coalesce(as.integer(.n_pts), 0L)
    )
  
  # 4. Sobrantes: si se audita solo el archivo/día subido, evaluar únicamente las fechas de ese archivo
  # (los sobrantes de días anteriores pertenecen al historial de la semana y no deben bloquear la carga actual)
  df_p_sobr_eval <- if (usar_filtro_fechas) {
    df_p_hasta_hoy %>%
      filter(!is.na(.f_prog) & .f_prog %in% fechas_f_ok)
  } else {
    df_p_hasta_hoy
  }
  
  df_sobr <- df_p_sobr_eval %>%
    distinct(.mod_p, .tur_p, .val_p, .var_p, .lab_p, .pts_p, .m_txt_p, .dni_p, .trab_p, .lider_p, .dia_p, .f_prog) %>%
    left_join(ejec_validos, by = c(".mod_p" = ".mod", ".tur_p" = ".tur", ".val_p" = ".val", ".var_p" = ".var", ".lab_p" = ".lab")) %>%
    filter(!is.na(.n_reg) & (.n_reg > .pts_p)) %>%
    transmute(
      `Día Programado`          = .dia_p,
      `Fecha Programada`        = as.character(.f_prog),
      `DNI Responsable`         = .dni_p,
      `Responsable Programado`  = .trab_p,
      `Líder Módulo`            = .lider_p,
      Módulo                    = .mod_p,
      Turno                     = .tur_p,
      Válvula                   = .val_p,
      Variedad                  = .var_p,
      `Labor Programada`        = .lab_p,
      `Muestra Programada`      = .m_txt_p,
      `Tipo de Sobrante`        = paste0(
        "Sobrante (", .n_reg, " de ", .pts_p,
        ifelse(.pts_p == 1L, " punto programado", " puntos programados"),
        ifelse(.n_reg > .n_pts, " · punto repetido)", ")")
      ),
      `Puntos Ejecutados`       = as.integer(.n_reg),
      `Puntos Registrados`      = .pts_todos_str,
      `Evaluadores Registrados` = .evals_reg
    )
  
  es_ok <- (nrow(df_c_prep) > 0) &&
           (nrow(df_p_hasta_hoy) > 0) &&
           (nrow(df_falt) == 0) &&
           (nrow(df_sobr) == 0) &&
           (nrow(df_no_prog) == 0) &&
           (nrow(df_futuros) == 0)
  
  list(
    es_valido               = es_ok,
    sem_eval                = sem_eval,
    hoy_txt                 = paste0(dia_hoy_lbl, " ", format(hoy_lima, "%d/%m/%Y")),
    corte_txt               = corte_txt,
    n_ejecutados            = nrow(df_c_prep),
    n_programados_hasta_hoy = nrow(df_p_vencido),
    n_faltantes             = nrow(df_falt),
    n_sobrantes             = nrow(df_sobr),
    n_no_programados        = nrow(df_no_prog),
    n_eval_no_asignado      = nrow(df_eval_na),
    n_futuros               = nrow(df_futuros),
    df_faltantes            = df_falt,
    df_sobrantes            = df_sobr,
    df_no_programados       = df_no_prog,
    df_eval_no_asignado     = df_eval_na,
    df_futuros              = df_futuros
  )
}


