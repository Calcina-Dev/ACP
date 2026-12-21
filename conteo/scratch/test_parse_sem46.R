source('d:/ACP/conteo/programaciones_engine.R')
f46 <- file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 46.xlsx")
cat('File exists?', file.exists(f46), '\n')

t0 <- Sys.time()
master_dni <- obtener_master_dni()
df_p46 <- parse_archivo_programacion_con_colores(f46, semana_override = 46L, master_dni = master_dni)
t1 <- Sys.time()

cat('Parsed Semana 46 in:', round(as.numeric(difftime(t1, t0, units='secs')), 2), 'seconds!\n')
cat('Rows:', nrow(df_p46), '\n')
print(head(df_p46, 2))
