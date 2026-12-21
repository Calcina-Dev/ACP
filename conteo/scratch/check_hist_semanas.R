source('d:/ACP/conteo/programaciones_engine.R')
hist <- cargar_o_sincronizar_conteo_historico()
cat('Rows per week in Conteo_de_Fruta_2026.xlsx:\n')
print(table(hist$Semana_Num))
