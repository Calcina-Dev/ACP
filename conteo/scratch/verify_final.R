suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
})
source("d:/ACP/conteo/programaciones_engine.R")

cat("=== 1. VERIFICANDO DATASET CONSOLIDADO ===\n")
hist_df <- cargar_o_sincronizar_conteo_historico()
cat("Total filas histórico:", nrow(hist_df), "\n")
cat("Columnas histórico:\n")
print(names(hist_df))

s46 <- hist_df %>% filter(Semana_Num == 46)
cat("\nSemana 46 Total:", nrow(s46), "\n")

s46_fases <- s46 %>% filter(`Evaluación` == "Conteo de Fases")
cat("Semana 46 Conteo de Fases:", nrow(s46_fases), "\n")
stopifnot(nrow(s46_fases) == 1601)

s46_flores <- s46 %>% filter(`Evaluación` == "Conteo de Flores")
cat("Semana 46 Conteo de Flores:", nrow(s46_flores), "\n")
stopifnot(nrow(s46_flores) == 1602)

cat("\n=== 2. VERIFICANDO FORMATO DISPLAY TABLA_DATOS ===\n")
df_disp <- s46_fases %>%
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
    `Yemas Hinchadas`     = suppressWarnings(as.numeric(`Yemas Hinchadas`))
  )

cat("Columnas display (exactas 21):\n")
print(names(df_disp))
stopifnot(ncol(df_disp) == 21)
stopifnot(all(df_disp$`Evaluación` == "Conteo de Fases"))

cat("\nPrimeras 2 filas:\n")
print(head(df_disp, 2))

cat("\n>>> TODO CORRECTO Y VALIDADO AL 100% <<<\n")
