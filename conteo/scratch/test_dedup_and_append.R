library(readxl)
library(dplyr)
library(lubridate)
library(openxlsx)

source("d:/ACP/conteo/programaciones_engine.R")

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"
upload_path <- "d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx"

# 1. Leer claves existentes en sheet BD de Conteo_de_Fruta_test.xlsx
cat("Leyendo columnas clave de BD en archivo test...\n")
t0 <- Sys.time()
# Leemos solo las columnas necesarias para generar las claves existentes
df_bd_keys <- read_excel(test_file, sheet = "BD", range = cell_cols(c("Fecha", "Modulo", "Turno", "Valvula", "Punto", "Tipo de Evaluación")))
cat("Lectura de claves tomó:", round(difftime(Sys.time(), t0, units = "secs"), 2), "segundos. Filas:", nrow(df_bd_keys), "\n")

# Clave compuesta
generar_clave_conteo <- function(fecha, mod, tur, valv, pto, tipo) {
  f_str <- as.character(as.Date(fecha))
  m_str <- as.character(suppressWarnings(as.numeric(mod)))
  t_str <- as.character(suppressWarnings(as.numeric(tur)))
  v_str <- as.character(suppressWarnings(as.numeric(valv)))
  p_str <- as.character(suppressWarnings(as.numeric(pto)))
  tipo_str <- toupper(trimws(as.character(tipo)))
  paste(f_str, m_str, t_str, v_str, p_str, tipo_str, sep = "___")
}

claves_existentes <- unique(generar_clave_conteo(
  df_bd_keys$Fecha,
  df_bd_keys$Modulo,
  df_bd_keys$Turno,
  df_bd_keys$Valvula,
  df_bd_keys$Punto,
  df_bd_keys$`Tipo de Evaluación`
))
claves_existentes <- setdiff(claves_existentes, c("", NA_character_))
cat("Claves únicas existentes en BD:", length(claves_existentes), "\n")

# Mapear datos a subir
df_sub_raw <- read_excel(upload_path, skip = 1)
df_sub_mapped <- mapear_reporte_a_bd_acp(df_sub_raw)

claves_nuevas <- generar_clave_conteo(
  df_sub_mapped$Fecha,
  df_sub_mapped$Modulo,
  df_sub_mapped$Turno,
  df_sub_mapped$Valvula,
  df_sub_mapped$Punto,
  df_sub_mapped$`Tipo de Evaluación`
)

es_duplicado <- claves_nuevas %in% claves_existentes
n_duplicados <- sum(es_duplicado)
n_nuevos     <- sum(!es_duplicado)

cat("Total filas en reporte subido:", nrow(df_sub_mapped), "\n")
cat("Filas ya existentes en BD:", n_duplicados, "\n")
cat("Filas nuevas a incorporar:", n_nuevos, "\n")
