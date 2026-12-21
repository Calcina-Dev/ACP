source("d:/ACP/conteo/programaciones_engine.R")
excel_onedrive <- "d:/ACP/conteo/PROGRAMACIONES_SEMANA_ACTUAL.xlsx"
df_dni_universe <- readxl::read_excel(excel_onedrive, sheet = "DNI") %>%
  mutate(
    DNI_str = trimws(as.character(as.integer(DNI))),
    Tiene_Equipo = grepl("^s[ií]", trimws(tolower(as.character(EQUIPO))))
  )

conteo_sample <- "d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx"
raw_c <- suppressMessages(readxl::read_excel(conteo_sample, skip = 1))
proc_c <- estandarizar_dataset_conteo(raw_c)

cat("Unique DNIs in conteo:", length(unique(proc_c$DNI)), "\n")
conteo_dni_match <- unique(proc_c$DNI)
matched <- conteo_dni_match %in% df_dni_universe$DNI_str
cat("Matched in universe:", sum(matched), "/", length(conteo_dni_match), "\n")
if (any(!matched)) {
  cat("Unmatched DNIs:", paste(conteo_dni_match[!matched], collapse=", "), "\n")
}

m <- df_dni_universe %>% filter(DNI_str %in% conteo_dni_match)
cat("Distribution of Tiene_Equipo among evaluators in sample:\n")
print(table(m$Tiene_Equipo))
print(m %>% select(DNI_str, EVALUADOR, EQUIPO, Tiene_Equipo) %>% head(15))
