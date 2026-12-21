library(dplyr)
library(readxl)

source("d:/ACP/conteo/programaciones_engine.R")

df_up <- read_excel("d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx", skip = 1)
df_up_mapped <- mapear_reporte_a_bd_acp(df_up)

dups <- df_up_mapped %>%
  group_by(Fecha, Modulo, Turno, Valvula, Punto, `Tipo de Evaluación`) %>%
  filter(n() > 1) %>%
  arrange(Fecha, Modulo, Turno, Valvula, Punto, `Tipo de Evaluación`, `Evaluación Fecha`)

print(dups[, c("Fecha", "Evaluación Fecha", "DNI", "Nombres", "Modulo", "Turno", "Valvula", "Punto", "Tipo de Evaluación", "TOTAL ORGANOS")])
