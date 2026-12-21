library(readxl)

f_up <- "d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx"
df_raw <- read_excel(f_up, skip = 1, n_max = 5)
print(names(df_raw))
print(head(df_raw, 2))
