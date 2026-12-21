source("d:/ACP/conteo/programaciones_engine.R")
excel_onedrive <- "d:/ACP/conteo/PROGRAMACIONES_SEMANA_ACTUAL.xlsx"
df_dni_universe <- readxl::read_excel(excel_onedrive, sheet = "DNI")
print(head(df_dni_universe))

# Check uploaded conteo file:
conteo_file <- "d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx"
df_conteo <- readxl::read_excel(conteo_file, skip = 3) # let's check skip
print(head(df_conteo[, 1:8]))
