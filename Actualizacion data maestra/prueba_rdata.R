# ==============================================================================
# SCRIPT: LEER EXCEL Y GUARDAR EN UN SOLO ARCHIVO RDATA
# ==============================================================================

# 1. Instalar y cargar librería para leer Excel
if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
library(readxl)

# 2. Definir las carpetas dinámicamente desde OneDrive del usuario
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

ruta_raiz_arandano <- resolver_raiz_arandano()
ruta_conteo  <- file.path(ruta_raiz_arandano, "Data Histórica", "Conteo")
ruta_etapas  <- file.path(ruta_raiz_arandano, "Data Histórica", "Etapas Fenologicas")
ruta_cosecha <- file.path(ruta_raiz_arandano, "Histórico de Cosecha")
ruta_censo   <- file.path(ruta_raiz_arandano, "Data Histórica", "Censo")

# 3. Función auxiliar para encontrar y leer el archivo (sea .xlsx o .xls)
cargar_excel <- function(directorio, nombre_base) {
  # Busca el archivo que coincida con el nombre y tenga extensión .xlsx o .xls
  archivo <- list.files(
    path = directorio, 
    pattern = paste0("^", nombre_base, ".*\\.(xlsx|xls)$"), 
    full.names = TRUE, 
    ignore.case = TRUE
  )
  
  if (length(archivo) == 0) {
    stop(paste("No se encontró el archivo:", nombre_base, "en la ruta:", directorio))
  }
  
  message("Leyendo archivo: ", basename(archivo[1]))
  return(read_excel(archivo[1]))
}

# 4. Lectura de las cuatro bases de datos
df_conteo       <- cargar_excel(ruta_conteo, "historico_conteo")
df_etapas       <- cargar_excel(ruta_etapas, "Historico_Etapas_Fenologicas")
df_cosecha      <- cargar_excel(ruta_cosecha, "BI_Cosecha2")
df_tratamientos <- cargar_excel(ruta_censo, "Historico_Tratamientos")



# 5. Guardar en un único archivo .RData
# (Puedes cambiar la ruta y nombre de salida donde prefieras guardarlo)
ruta_salida_rdata <- "D:/datos_historicos_arandano.RData"

save(df_conteo, df_etapas, df_cosecha, df_tratamientos, file = ruta_salida_rdata)
message("✓ Archivo guardado exitosamente en: ", ruta_salida_rdata)