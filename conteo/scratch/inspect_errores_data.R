library(dplyr)
library(readxl)

source("d:/ACP/conteo/programaciones_engine.R")

df_c <- readRDS(RUTA_CONTEO_CACHE_RDS)
cat("Total rows in conteo RDS:", nrow(df_c), "\n")
cat("Evaluations table:\n")
print(table(df_c$Evaluación, useNA = "always"))

# Let's inspect uploaded file
df_up <- read_excel("d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx", skip = 1)
df_up_mapped <- mapear_reporte_a_bd_acp(df_up)
cat("\nUploaded mapped rows:", nrow(df_up_mapped), "\n")
print(table(df_up_mapped$`Tipo de Evaluación`, useNA = "always"))

# Check duplicates in uploaded mapped
cat("\nChecking duplicate entries in upload (Fecha, Modulo, Turno, Valvula, Punto, Tipo de Evaluación):\n")
dups_up <- df_up_mapped %>%
  group_by(Fecha, Modulo, Turno, Valvula, Punto, `Tipo de Evaluación`) %>%
  filter(n() > 1) %>%
  ungroup()
cat("Duplicate rows in upload:", nrow(dups_up), "\n")

# Check potential digit errors (outliers, extreme values, 0 total organs, etc.)
cat("\nSummary of TOTAL ORGANOS by evaluation in upload:\n")
df_up_mapped %>%
  group_by(`Tipo de Evaluación`) %>%
  summarise(
    min_org = min(`TOTAL ORGANOS`, na.rm = TRUE),
    q25 = quantile(`TOTAL ORGANOS`, 0.25, na.rm = TRUE),
    median = median(`TOTAL ORGANOS`, na.rm = TRUE),
    q75 = quantile(`TOTAL ORGANOS`, 0.75, na.rm = TRUE),
    max_org = max(`TOTAL ORGANOS`, na.rm = TRUE),
    n_ceros = sum(`TOTAL ORGANOS` == 0, na.rm = TRUE),
    n_altos = sum(`TOTAL ORGANOS` > 500, na.rm = TRUE),
    .groups = "drop"
  ) %>% print()
