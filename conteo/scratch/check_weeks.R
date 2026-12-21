source('d:/ACP/conteo/programaciones_engine.R')
prog <- cargar_o_sincronizar_programaciones()
hist <- cargar_o_sincronizar_conteo_historico()

cat('Weeks in Programaciones (', length(unique(prog$data$Semana_Num)), '):\n')
print(sort(unique(prog$data$Semana_Num), decreasing = TRUE))

cat('\nWeeks in Conteo Histórico (', length(unique(hist$Semana_Num)), '):\n')
print(sort(unique(hist$Semana_Num), decreasing = TRUE))
