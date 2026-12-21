library(readxl)
library(dplyr)
library(lubridate)
library(openxlsx)

source("d:/ACP/conteo/programaciones_engine.R")

cat("Testing analizar_conteo_para_consolidar logic...\n")
df_sub_raw <- read_excel("d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx", skip = 1)

# Test function
analizar_test <- function(df_mapped) {
  df_hist <- readRDS(RUTA_CONTEO_CACHE_RDS)
  f_str <- as.character(as.Date(df_mapped$Fecha))
  keys_new <- paste(f_str, df_mapped$Modulo, df_mapped$Turno, df_mapped$Valvula, df_mapped$Punto, toupper(trimws(df_mapped$`Tipo de Evaluación`)), sep = "___")
  
  f_hist_col <- if ("Fecha" %in% names(df_hist)) df_hist$Fecha else df_hist$`Fecha de Evaluación`
  f_hist_str <- as.character(as.Date(extraer_solo_fecha(f_hist_col)))
  lab_col <- if ("Tipo de Evaluación" %in% names(df_hist)) df_hist$`Tipo de Evaluación` else df_hist$Evaluación
  keys_hist <- paste(f_hist_str, df_hist$Modulo, df_hist$Turno, df_hist$Valvula, df_hist$Punto, toupper(trimws(lab_col)), sep = "___")
  keys_hist_set <- unique(keys_hist[!is.na(keys_hist) & nzchar(keys_hist)])
  
  es_duplicado <- keys_new %in% keys_hist_set
  df_nuevas <- df_mapped[!es_duplicado, ]
  
  list(
    total_filas  = nrow(df_mapped),
    n_nuevas     = nrow(df_nuevas),
    n_duplicadas = sum(es_duplicado),
    fechas       = sort(unique(na.omit(f_str))),
    semanas      = sort(unique(na.omit(df_mapped$Semana))),
    modulos      = sort(unique(na.omit(df_mapped$Modulo)))
  )
}

# Source mapping function
source("d:/ACP/conteo/scratch/test_mapping_engine.R")
res <- analizar_test(df_mapped)
cat("Analisis summary:\n")
print(res[c("total_filas", "n_nuevas", "n_duplicadas", "fechas", "semanas")])
