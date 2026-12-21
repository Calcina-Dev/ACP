suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
})
source("d:/ACP/conteo/programaciones_engine.R")

df_hist <- cargar_o_sincronizar_conteo_historico()
raw_sub <- suppressMessages(readxl::read_excel("d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx", skip = 1))
df_sub  <- estandarizar_dataset_conteo(raw_sub)

cat("df_hist total:", nrow(df_hist), "\n")
cat("df_sub total:", nrow(df_sub), "\n")

sem_actual <- 47L
df_sub_actual <- df_sub %>% filter(Semana_Num == sem_actual)
if (nrow(df_sub_actual) == 0 && nrow(df_sub) > 0) df_sub_actual <- df_sub %>% mutate(Semana_Num = sem_actual)

df_hist_anterior <- df_hist %>% filter(Semana_Num < sem_actual)

combined <- bind_rows(df_sub_actual, df_hist_anterior)
cat("Combined total:", nrow(combined), "\n")

cat("\nCheck Semana 47 in combined:\n")
s47 <- combined %>% filter(Semana_Num == 47)
cat("Rows:", nrow(s47), "(Expected: 1,270 from subido)\n")
stopifnot(nrow(s47) == 1270)

cat("\nCheck Semana 46 in combined:\n")
s46 <- combined %>% filter(Semana_Num == 46)
cat("Rows:", nrow(s46), "(Expected: 3,203 from consolidado)\n")
stopifnot(nrow(s46) == 3203)

cat("\nCheck Semana 45 in combined:\n")
s45 <- combined %>% filter(Semana_Num == 45)
cat("Rows:", nrow(s45), "(Expected: 3,176 from consolidado)\n")
stopifnot(nrow(s45) == 3176)

cat("\nAll weeks present:\n")
print(sort(unique(combined$Semana_Num), decreasing = TRUE))

cat("\n>>> PERFECTO! LOGICA VALIDADA AL 100% <<<\n")
