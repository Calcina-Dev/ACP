# ==============================================================================
# Configuración general del proyecto Testblock - Ciclos de Maduración Arándano
# ==============================================================================

# Resolvedor dinámico de raíz OneDrive por usuario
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

# Ruta al archivo Excel fuente
RUTA_EXCEL_FUENTE <- file.path(
  resolver_raiz_arandano(),
  "Campaña 26-27/Test block/Maduración",
  "Ciclos de maduración, ACP Arándano 2026.xlsx"
)

HOJA_EXCEL_FUENTE <- "Hoja1"

# Carpeta de salida dentro del proyecto
DIR_OUTPUT <- "output"

# Catálogo oficial secuencial de estadios fenológicos (0 = Botón Floral -> 8 = Baya Cosechable)
# Alineado secuencialmente con el proyecto conteo
CATALOGO_ESTADOS <- tibble::tibble(
  id_oficial = 0:8,
  descripcion_oficial = c(
    "Boton Floral",
    "Flor",
    "Baya Pequeña",
    "Baya Verde",
    "Baya Fase 01",
    "Baya Fase 02",
    "Baya Crema",
    "Baya Madura",
    "Baya Cosechable"
  )
)

# Mapeo de corrección de colores genéricos a nombre oficial (validado por fecha y estadio)
MAPEO_COLORES <- c(
  "Color 3" = "Rojo",
  "Color 4" = "Azul"
)

# Normalización de texto para emparejar descripciones (sin tildes, minúsculas, espacios limpios)
normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x[x == "" | toupper(x) == "NULL" | toupper(x) == "NA"] <- NA_character_
  x_norm <- tolower(x)
  x_norm <- iconv(x_norm, from = "", to = "ASCII//TRANSLIT")
  x_norm <- gsub("\\s+", " ", x_norm)
  trimws(x_norm)
}
